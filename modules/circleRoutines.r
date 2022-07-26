###########################
# Circle perimetry routines
###########################
# get test locations
receiveCircleLocs <- function(msg) {
  if(length(msg) < 1) return(NULL)
  msg <- as.numeric(strsplit(msg, split = " ")[[1]])
  nlocs <- msg[1]
  msg <- msg[-1] # remove setting parameters
  if(length(msg) != 4 * nlocs) return(NULL)
  return(data.frame(x = msg[c(1:nlocs)], y = msg[(nlocs + 1):(2 * nlocs)],
                    size = msg[(2 * nlocs + 1):(3 * nlocs)],
                    th = msg[(3 * nlocs + 1):(4 * nlocs)]))
}
# prepare test settings for height estimation
heightSetup <- function(appParams, pars, locs) {
  # make stimulus helper, locations waves, initial locations, and response window
  makeStimHelper <- function(x, y, size) {  # returns a function of (db,n)
    ff <- function(db, n) db + n
    body(ff) <- substitute({
      s <- list(x = x, y = y, size = size, level = dbTocd(db, 10000 / pi),
                duration = appParams$presTime, responseWindow = appParams$respWin)
      class(s) <- "opiStaticStimulus"
      return(s)
    }, list(x = x, y = y, size = size))
    return(ff)
  }
  states <- initHeightStates(pars$eye, appParams, locs)
  settings <- initHeightSettings(appParams, pars, locs, makeStimHelper)
  return(list(states = states, settings = settings))
}
# prepare test settings for circle perimetry
circleSetup <- function(appParams, pars, locs) {
  # make stimulus helper, locations waves, initial locations, and response window
  makeStimHelper <- function(x, y, size) {  # returns a function of (db,n)
    ff <- function(db, n) db + n
    body(ff) <- substitute({
      s <- list(x = x, y = y, size = size, level = dbTocd(db, 10000 / pi),
                duration = appParams$presTime, responseWindow = appParams$respWin)
      class(s) <- "opiStaticStimulus"
      return(s)
    }, list(x = x, y = y, size = size))
    return(ff)
  }
  states <- initCircleStates(pars$eye, pars$nreps, locs, makeStimHelper)
  settings <- initCircleSettings(appParams, pars, locs)
  return(list(states = states, settings = settings))
}
# init states for height estimation perimetry
initHeightStates <- function(eye, appParams, locs) {
  states <- NULL
  # add offset to the domain
  offset <- 5
  domain <- seq(appParams$maxStim - offset, appParams$minStim + offset)
  # All points used as one.
  states <- ZEST.start(domain = domain,
                       prior = prior_pmf(domain, appParams$guess, appParams$priorSd),
                       stopType = "N", stopValue = 12,
                       minStimulus = appParams$maxStim, maxStimulus = appParams$minStim,
                       maxSeenLimit = appParams$maxSeen, minNotSeenLimit = appParams$minNotSeen,
                       stimChoice = appParams$stimChoice, makeStim = NULL)
  return(states)
}
# init settings for height estimation 
initHeightSettings <- function(appParams, pars, locs, makeStimHelper) {
  settings <- pars
  settings$makeStimHelper <- makeStimHelper
  settings$minstim <- appParams$minStim
  settings$maxstim <- appParams$maxStim
  settings$locs <- locs
  settings$locs$level <- NA
  settings$locs$seen <- NA
  settings$locs$th <- NA
  return(settings)
}
# init states for circle perimetry
initCircleStates <- function(eye, nreps, locs, makeStimHelper) {
  states <- NULL
  if(eye == "L") locs$x <- -locs$x
  for(loc in 1:nrow(locs))
    states[[loc]] <- circle.start(locs$x[loc], locs$y[loc], locs$size[loc],
                                  locs$th[loc], nreps, makeStimHelper)
  return(states)
}
# init setigns for circle perimetry
initCircleSettings <- function(appParams, pars, locs) {
  settings <- pars
  settings$machine <- appParams$machine
  settings$respWin <- appParams$respWin
  settings$unfinished <- 1:nrow(locs)
  return(settings)
}
# process height estimation step
heightStep <- function(states, settings) {
  # present stimulus and obtain response
  onset <- format(Sys.time(), "%H:%M:%OS3")
  sr <- height.step(states, settings)
  # wait times
  if(sr$resp$seen) Sys.sleep(runif(1, 500, 1000) / 1000) # TODO
  else Sys.sleep(500 / 1000) # TODO
  # Once all 8 points have been presented, select the 4 more likely to not have damage
  if(length(sr$state$responses) == 8) {
    newLocs <- sr$settings$locs[order(sr$settings$locs$th, decreasing = TRUE),]
    newLocs <- newLocs[order(newLocs$seen, decreasing = TRUE),][1:4,]
    newLocs$seen <- NA
    sr$settings$locs <- rbind(sr$settings$locs, newLocs[sample(4),])
  }
  return(list(states = sr$state, # updated state
              settings = sr$settings,
              res = list(x = sr$x, y = sr$y, seen = sr$resp$seen, time = sr$resp$time,
                         level = sr$level, th = sr$th, done = ZEST.stop(sr$state),
                         trackEvents = ifelse(sr$state$machine == "Compass", sr$resp$num_track_events, NA),
                         motorFails = ifelse(sr$state$machine == "Compass", sr$resp$num_motor_fails, NA),
                         pupild = ifelse(sr$state$machine == "Compass", sr$resp$pupil_diam, NA),
                         onset = onset)))
}
# process circle perimetry step
circleStep <- function(states, settings) {
  # choose next location to test by growth pattern wave
  if(length(settings$unfinished) == 1)
    loc <- settings$unfinished
  else
    loc <- sample(settings$unfinished, 1)
  # present stimulus and obtain response
  onset <- format(Sys.time(), "%H:%M:%OS3")
  sr <- circle.step(states[[loc]])
  if(sr$resp$seen & substr(settings$machine, 1, 3) == "Sim")
    sr$resp$time <- round(runif(1, 300, settings$respWin))
  # patch: simulation for testing the algorithm
  if(settings$machine == "SimHenson")
    if(simulatedDamage(sr$state$x, sr$state$y)) {
      sr$resp$seen <- FALSE
      sr$state$responses[length(sr$state$responses)] <- FALSE
    }
  states[[loc]] <- sr$state
  if(circle.stop(sr$state))
    settings$unfinished <- settings$unfinished[-which(settings$unfinished == loc)]
  # wait times
  if(sr$resp$seen) Sys.sleep(runif(1, 500, 1000) / 1000) # TODO
  else Sys.sleep(500 / 1000) # TODO
  return(list(states = states, # updated state
              settings = settings,
              res = list(x = sr$state$x, y = sr$state$y, seen = sr$resp$seen, time = sr$resp$time,
                         level = circle.final(sr$state), th = sr$state$level, done = circle.stop(sr$state),
                         trackEvents = ifelse(settings$machine == "Compass", sr$resp$num_track_events, NA),
                         motorFails = ifelse(settings$machine == "Compass", sr$resp$num_motor_fails, NA),
                         pupild = ifelse(settings$machine == "Compass", sr$resp$pupil_diam, NA),
                         onset = onset)))
}
# Height estimation step
height.step <- function(state, settings) {
  locs <- settings$locs
  idx <- which(is.na(locs$seen))[1]
  state$makeStim <- settings$makeStimHelper(locs$x[idx], locs$y[idx], locs$size[idx])
  sr <- ZEST.step(state)
  th <- ZEST.final(sr$state)
  th <- ifelse(th > settings$minstim, settings$minstim, th)
  th <- ifelse(th < settings$maxstim, settings$maxstim, th)
  level <- tail(sr$state$stimuli, 1)
  settings$locs$level[idx] <- level
  settings$locs$seen[idx] <- sr$resp$seen
  settings$locs$th[idx] <- th
  return(list(x = locs$x[idx], y = locs$y[idx], level = level, th = th,
              state = sr$state, settings = settings, resp = sr$resp))
}
# circle algorithm algorithms
circle.start <- function(x, y, size, th, nreps, makeStimHelper) {
  stim <- makeStimHelper(x, y, size)(th)
  return(list(
    x = x, y = y, size = size, level = th,
    stim = stim,
    nreps = nreps,
    responses = NULL))
}
circle.step <- function(state) {
  resp <- opiPresent(state$stim)
  state$responses <- c(state$responses, resp$seen)
  return(list(state = state, resp = resp))
}
circle.stop <- function(state)
  return(any(state$responses) || length(state$responses) == state$nreps)
circle.final <- function(state)
  return(sum(state$responses) / length(state$responses))
# send test results to client
returnHeightResults <- function(res)
  ShinyReceiver$push(title = "HEIGHTRESULT",
                     message = paste(res$x, res$y, res$seen, res$time, res$level, res$th, res$done,
                                     res$trackEvents, res$motorFails, res$pupild, res$onset))
returnCircleResults <- function(res)
  ShinyReceiver$push(title = "CIRCLERESULT",
                     message = paste(res$x, res$y, res$seen, res$time, res$level, res$th, res$done,
                                     res$trackEvents, res$motorFails, res$pupild, res$onset))
# simulation for testing with SimHenson
simulatedDamage <- function(x, y) {
  psi1u <- -88.9
  psi2u <- -132
  psi1l <- 147.3
  psi2l <- 168.3
  psi <- loc2psi(data.frame(x = x, y = y))
  if((psi >= psi2u & psi <= psi1u) || (psi >= psi1l & psi <= psi2l)) return(TRUE)
  return(FALSE)
}