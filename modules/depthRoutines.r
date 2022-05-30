####################################
# Scotoma depth perimetry routines
####################################
# get test locations
receiveDepthLocs <- function(msg) {
  if(length(msg) < 1) return(NULL)
  msg <- as.numeric(strsplit(msg, split = " ")[[1]])
  nlocs <- msg[1]
  msg <- msg[-1] # remove setting parameters
  if(length(msg) != 4 * nlocs) return(NULL)
  return(data.frame(x = msg[c(1:nlocs)], y = msg[(nlocs + 1):(2 * nlocs)],
                    size = msg[(2 * nlocs + 1):(3 * nlocs)],
                    th = msg[(3 * nlocs + 1):(4 * nlocs)]))
}
# prepare test settings
depthSetup <- function(machine, appParams, pars, locs) {
  makeStimHelper <- function(x, y, size) {  # returns a function of (db,n)
    ff <- function(db, n) db + n
    body(ff) <- substitute({
      s <- list(x = x, y = y, size = size, level = dbTocd(db),
                duration = appParams$presTime, responseWindow = appParams$respWin)
      class(s) <- "opiStaticStimulus"
      return(s)
    }, list(x = x, y = y, size))
    return(ff)
  }
  # get the rest of algorithm-dependent parameters
  st <- initStates(pars$algorithm, appParams, locs)
  settings <- initSettings(machine, pars, makeStimHelper, st$domain, appParams, locs)
  return(list(states = st$states, settings = settings))
}
# create states
initStates <- function(algorithm, appParams, locs) {
  states <- NULL
  if(algorithm == "ZEST") {
    # add offset to the domain
    offset <- 5
    domain <- seq(appParams$maxStim - offset, appParams$minStim + offset)
    # we do not pass the makeStim here, but generate one at every iteration to be
    # able to modify the response window
    for(i in 1:nrow(locs))
      states[[i]] <- ZEST.start(domain = domain,
                                prior = prior_pmf(domain, locs$th[i], appParams$priorSd),
                                stopType = appParams$stopType, stopValue = appParams$stopValue,
                                minStimulus = appParams$maxStim, maxStimulus = appParams$minStim,
                                maxSeenLimit = appParams$maxSeen, minNotSeenLimit = appParams$minNotSeen,
                                stimChoice = appParams$stimChoice, makeStim = NULL)
  } else {
    domain <- seq(appParams$maxStim, appParams$minStim)
    if(algorithm == "FT") {
      for(i in 1:nrow(locs))
        states[[i]] <- FT.start(est = appParams$guess, instRange = c(min(domain), max(domain)), makeStim = NULL)
    } else if(algorithm == "staircase") {
      for(i in 1:nrow(locs))
        states[[i]] <- fourTwo.start(est = appParams$guess, instRange = c(min(domain), max(domain)), makeStim = NULL)
    }
  }
  return(list(domain = domain, states = states))
}
# create settings
initSettings <- function(machine, pars, makeStimHelper, domain, appParams, locs) {
  settings <- NULL
  if(pars$eye == "L") locs$x <- -locs$x
  if(pars$algorithm == "ZEST") {
    settings$stepf <- ZEST.step
    settings$stopf <- ZEST.stop
    settings$finalf <- ZEST.final
  } else if(pars$algorithm == "FT") {
    settings$stepf <- FT.step
    settings$stopf <- FT.stop
    settings$finalf <- FT.final2
  } else if(pars$algorithm == "staircase") {
    settings$stepf <- fourTwo.step
    settings$stopf <- fourTwo.stop
    settings$finalf <- fourTwo.final2
  }
  if(!is.null(settings)) {
    settings$machine <- machine
    settings$algorithm <- pars$algorithm
    settings$eye <- pars$eye
    settings$x <- locs$x
    settings$y <- locs$y
    settings$size <- locs$size
    settings$unfinished <- 1:nrow(locs)
    # make stimulus helper, locations waves, initial locations, and response window
    settings$makeStimHelper <- makeStimHelper
    settings$domain <- domain
    settings$minstim <- appParams$minStim
    settings$maxstim <- appParams$maxStim
    settings$respWin <- appParams$respWin
  }
  return(settings)
}
# process test step
depthStep <- function(states, settings) {
  # choose next location to test by growth pattern wave
  if(length(settings$unfinished) == 1)
    loc <- settings$unfinished
  else
    loc <- sample(settings$unfinished, 1)
  # update the makeStim with the most current response time
  states[[loc]]$makeStim <- settings$makeStimHelper(settings$x[loc], settings$y[loc], settings$size[loc])
  # present stimulus and obtain response
  onset <- format(Sys.time(), "%H:%M:%OS3")
  sr <- settings$stepf(states[[loc]])
  if(sr$resp$seen & substr(settings$machine, 1, 3) == "Sim")
    sr$resp$time <- round(runif(1, 300, settings$respWin))
  states[[loc]] <- sr$state # update state
  # if location finished
  if(settings$stopf(states[[loc]]))
    # remove terminated location from queue
    settings$unfinished <- settings$unfinished[-which(settings$unfinished == loc)]
  th <- settings$finalf(states[[loc]])
  th <- ifelse(th > settings$minstim, settings$minstim, th)
  th <- ifelse(th < settings$maxstim, settings$maxstim, th)
  done <- settings$stopf(states[[loc]])
  level <- tail(sr$state$stimuli, 1)
  # wait times
  if(sr$resp$seen) Sys.sleep(runif(1, 500, 1000) / 1000)  # TODO
  return(list(states = states, # updated states
              settings = settings, # updated settings
              res = list(x = settings$x[loc], y = settings$y[loc], level = level,
                         seen = sr$resp$seen, time = sr$resp$time, done = done, th = round(th),
                         trackEvents = ifelse(settings$machine == "Compass", sr$resp$num_track_events, NA),
                         motorFails = ifelse(settings$machine == "Compass", sr$resp$num_motor_fails, NA),
                         pupild = ifelse(settings$machine == "Compass", sr$resp$pupil_diam, NA),
                         onset = onset)))
}
depthCatchTrial <- function(settings, pars) {
  # return selected location with values for catch trial
  stim <- settings$makeStimHelper(pars$x, pars$y, pars$size)(pars$db, 0)
  onset <- format(Sys.time(), "%H:%M:%OS3")
  res <- opiPresent(stim)
  # wait times
  if(res$seen) Sys.sleep(runif(1, 500, 1000) / 1000)  # TODO
  return(list(loc = pars$loc, x = stim$x, y = stim$y, level = pars$db,
              seen = res$seen, time = res$time, done = FALSE, th = pars$db,
              trackEvents = ifelse(settings$machine == "Compass", sr$resp$num_track_events, NA),
              motorFails = ifelse(settings$machine == "Compass", sr$resp$num_motor_fails, NA),
              pupild = ifelse(settings$machine == "Compass", sr$resp$pupil_diam, NA),
              onset = onset))
}
# Staircase final function
fourTwo.final2 <- function(state) {
  # if done, then send final result. If no reversals yet, then starting estimate
  if(!is.na(state$stairResult)) return(state$stairResult)
  if(length(unique(state$responses)) < 2) return(state$startingEstimate)
  # average the last seen and the last not seen
  return((tail(state$stimuli[state$responses], 1) + tail(state$stimuli[!state$responses], 1) / 2))
}
# Full Threshold final function. Same as for Staircase
FT.final2 <- function(state) {
  est <- FT.final(state)
  return(ifelse(is.na(est), state$startingEstimate, est))
}
# send test results to client
returnDepthResults <- function(res)
  ShinyReceiver$push(title = "DEPTHRESULT",
                     message = paste(res$x, res$y, res$level, res$seen, res$time, res$done,
                                     res$th, res$trackEvents, res$motorFails, res$pupild, res$onset))