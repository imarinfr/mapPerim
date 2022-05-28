#####################################
# Blind spot search and test routines
#####################################
# prepare search
searchBsSetup <- function(appParams, pars) {
  state <- pars
  state$machine <- appParams$machine
  state$respWin <- appParams$respWin
  state$makeStimHelper <- function(x, y) {  # returns a function of (n)
    ff <- function(n) n
    body(ff) <- substitute({
      s <- list(x = x, y = y, size = appParams$size, level = dbTocd(pars$db),
                duration = appParams$presTime, responseWindow = appParams$respWin)
      class(s) <- "opiStaticStimulus"
      return(s)
    }, list(x = x, y = y))
    return(ff)
  }
  state$locs <- data.frame(x = state$xstep1, y = state$ystep1,
                           reversal = 0, seen = NA)
  state$done <- FALSE
  state$xlim <- c(NA, NA)
  state$ylim <- c(NA, NA)
  return(state)
}
# process search step
searchBsStep <- function(state) {
  # present stimulus and obtain response
  onset <- format(Sys.time(), "%H:%M:%OS3")
  sr <- performSearchBsStep(state)
  # wait times
  if(sr$resp$seen) Sys.sleep(runif(1, 500, 1000) / 1000) # TODO
  else Sys.sleep(500 / 1000) # TODO
  return(list(state = sr$state, # updated state
              res = list(x = sr$x, y = sr$y, seen = sr$resp$seen, time = sr$resp$time, done = sr$state$done,
                         trackEvents = ifelse(sr$state$machine == "Compass", sr$resp$num_track_events, NA),
                         motorFails = ifelse(sr$state$machine == "Compass", sr$resp$num_motor_fails, NA),
                         pupild = ifelse(sr$state$machine == "Compass", sr$resp$pupil_diam, NA),
                         onset = onset)))
}
# run search step
performSearchBsStep <- function(state) {
  idx <- nrow(state$locs)
  # get current test location
  x <- state$locs$x[idx]
  y <- state$locs$y[idx]
  stim <- state$makeStimHelper(ifelse(state$eye == "R", x, -x), y)(0)
  resp <- opiPresent(stim)
  if(resp$seen & substr(state$machine, 1, 3) == "Sim")
    resp$time <- round(runif(1, 300, state$respWin))
  # patch: simulation for testing the algorithm
  if(state$machine == "SimHenson")
    resp$seen <- simulateBlindSpot(x, y)
  state$locs$seen[idx] <- resp$seen
  state$locs <- switch(as.character(state$locs$reversal[idx]),
    "0" = { # left limit
      if(sum(state$locs$reversal == 0) == 1 || state$locs$seen[idx] - state$locs$seen[idx - 1] == 0)
        rbind(state$locs, getNextLocation(x, y, state$xbig, 0, 0))
      else
        rbind(state$locs, getNextLocation(x, y, -state$xsmall, 0, 1)) # reversal 1
    },
    "1" = { # left limit
      if(state$locs$seen[idx] - state$locs$seen[idx - 1] == 0)
        rbind(state$locs, getNextLocation(x, y, -state$xsmall, 0, 1))
      else { # left limit found: move on to right limit
        state$xlim[1] <- max(state$locs$x[state$locs$seen])
        rbind(state$locs, getNextLocation(max(state$locs$x), y, state$xsmall, 0, 2)) # reversal 2
      }
    },
    "2" = { # right limit
      if(sum(state$locs$reversal == 2) == 1 || state$locs$seen[idx] - state$locs$seen[idx - 1] == 0)
        rbind(state$locs, getNextLocation(x, y, state$xsmall, 0, 2))
      else
        rbind(state$locs, getNextLocation(x, y, -state$xsmall, 0, 3)) # reversal 3
    },
    "3" = { # right limit
      if(state$locs$seen[idx] - state$locs$seen[idx - 1] == 0)
        rbind(state$locs, getNextLocation(x, y, -state$xsmall, 0, 3))
      else { # right limit found: move on to bottom limit
        state$xlim[2] <- min(state$locs$x[state$locs$x > state$xlim[1] & state$locs$seen])
        rbind(state$locs, getNextLocation(mean(state$xlim), state$ystep2, 0, 0, 4)) # reversal 4
      }
    },
    "4" = { # bottom limit
      if(sum(state$locs$reversal == 4) == 1 || state$locs$seen[idx] - state$locs$seen[idx - 1] == 0)
        rbind(state$locs, getNextLocation(x, y, 0, state$ybig, 4))
      else {
        rbind(state$locs, getNextLocation(x, y, 0, -state$ysmall, 5)) # reversal 1
      }
    },
    "5" = { # bottom limit
      if(state$locs$seen[idx] - state$locs$seen[idx - 1] == 0)
        rbind(state$locs, getNextLocation(x, y, 0, -state$ysmall, 5))
      else { # bottom limit found: move on to top limit
        state$ylim[1] <- max(state$locs$y[state$locs$seen])
        rbind(state$locs, getNextLocation(x, max(state$locs$y), 0, state$ysmall, 6)) # reversal 2
      }
    },
    "6" = { # top limit
      if(sum(state$locs$reversal == 6) == 1 || state$locs$seen[idx] - state$locs$seen[idx - 1] == 0)
        rbind(state$locs, getNextLocation(x, y, 0, state$ysmall, 6))
      else
        rbind(state$locs, getNextLocation(x, y, 0, -state$ysmall, 7)) # reversal 3
    },
    "7" = { # top limit
      if(state$locs$seen[idx] - state$locs$seen[idx - 1] == 0)
        rbind(state$locs, getNextLocation(x, y, 0, -state$ysmall, 7))
      else { # top limit found: finish test
        state$ylim[2] <- min(state$locs$y[state$locs$y > state$ylim[1] & state$locs$seen])
        state$done <- TRUE
        state$locs
      }
    }
  )
  # check if done or test limits reached
  if(tail(state$locs$x, 1) > 25 | tail(state$locs$y, 1) > 18) state$done <- TRUE
  return(list(x = x, y = y, state = state, resp = resp))
}
# get next test location in search blind spot algorithm
getNextLocation <- function(x, y, xstep, ystep, reversal)
  return(data.frame(x = x + xstep, y = y + ystep,
                    reversal = reversal, seen = NA))
# prepare search
testBsSetup <- function(appParams, pars) {
  state <- pars
  state$machine <- appParams$machine
  state$stim <- list(x = ifelse(state$eye == "R", state$x, -state$x),
                     y = state$y, size = state$size, level = state$db,
                     duration = appParams$presTime,
                     responseWindow = appParams$respWin)
  class(state$stim) <- "opiStaticStimulus"
  state$seen <- NULL
  state$done <- FALSE
  return(state)
}
# process search step
testBsStep <- function(state) {
  # present stimulus and obtain response
  onset <- format(Sys.time(), "%H:%M:%OS3")
  sr <- tryCatch(performTestBsStep(state), error = function(e) NULL)
  # wait times
  if(tail(sr$state$seen, 1)) Sys.sleep(runif(1, 500, 1000) / 1000) # TODO
  else Sys.sleep(500 / 1000) # TODO
  return(list(state = sr$state, # updated state
              res = list(x = sr$state$x, y = sr$state$y,
                         seen = tail(sr$state$seen, 1), time = sr$resp$time, done = sr$state$done,
                         trackEvents = ifelse(sr$state$machine == "Compass", sr$resp$num_track_events, NA),
                         motorFails = ifelse(sr$state$machine == "Compass", sr$resp$num_motor_fails, NA),
                         pupild = ifelse(sr$state$machine == "Compass", sr$resp$pupil_diam, NA),
                         onset = onset)))
}
# run search step
performTestBsStep <- function(state) {
  resp <- opiPresent(state$stim)
  state$seen <- c(state$seen, resp$seen)
  if(length(state$seen) == state$reps) state$done <- TRUE
  return(list(state = state, resp = resp))
}
# send blind spot search and test results to client
returnBsResults <- function(res)
  ShinyReceiver$push(title = "BSRESULT",
                     message = paste(res$x, res$y, res$seen, res$time, res$done,
                                     res$trackEvents, res$motorFails, res$pupild, res$onset))
# simulation for testing with SimHenson
simulateBlindSpot <- function(x, y) {
  cx <- 12
  cy  <- -1
  rx <- 3
  ry <- 4
  return((x - cx)^2 / rx^2 + (y - cy)^2 / ry^2 > 1)
}