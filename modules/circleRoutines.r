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
                    db = msg[(3 * nlocs + 1):(4 * nlocs)]))
}
# prepare test settings for height estimation and circle perimetry
circleSetup <- function(type, appParams, pars, locs) {
  # make stimulus helper, locations waves, initial locations, and response window
  makeStimHelper <- function(x, y, size) {  # returns a function of (db,n)
    ff <- function(db, n) db + n
    body(ff) <- substitute({
      s <- list(x = x, y = y, size = size, level = dbTocd(db),
                duration = appParams$presTime, responseWindow = appParams$respWin)
      class(s) <- "opiStaticStimulus"
      return(s)
    }, list(x = x, y = y, size = size))
    return(ff)
  }
  if(type == "height") states <- initHeightStates(pars$eye, appParams, locs)
  if(type == "circle") states <- initCircleStates(pars$eye, pars$nreps, locs, makeStimHelper)
  settings <- initSettings(type, appParams, pars, locs, makeStimHelper)
  return(list(states = states, settings = settings))
}
# init states for height estimation perimetry
initHeightStates <- function(eye, appParams, locs) {
  states <- NULL
  # add offset to the domain
  offset <- 5
  domain <- seq(appParams$maxStim - offset, appParams$minStim + offset)
  # All points used as one.
  states[[1]]$zest <- ZEST.start(domain = domain,
                                 prior = prior_pmf(domain, appParams$guess, appParams$priorSd),
                                 stopType = "N", stopValue = 12,
                                 minStimulus = appParams$maxStim, maxStimulus = appParams$minStim,
                                 maxSeenLimit = appParams$maxSeen, minNotSeenLimit = appParams$minNotSeen,
                                 stimChoice = appParams$stimChoice, makeStim = NULL)
  return(states)
}
# init states for circle perimetry
initCircleStates <- function(eye, nreps, locs, makeStimHelper) {
  print("circle states")
  states <- NULL
  if(eye == "L") locs$x <- -locs$x
  for(i in 1:nrow(locs)) {
    stim <- makeStimHelper(locs$x[i], locs$y[i], locs$size[i])(locs$db[i])
    states[[i]] <- circle.start(locs$db[i], nreps, stim)
  }
  return(states)
}
# init states
initSettings <- function(type, appParams, pars, locs, makeStimHelper) {
  settings <- pars
  if(type == "height") {
    settings$stepf <- height.step
    settings$stopf <- ZEST.stop
    settings$finalf <- ZEST.final
  } else {
    settings$stepf <- circle.step
    settings$stopf <- circle.stop
    settings$finalf <- circle.final
  }
  settings$makeStimHelper <- makeStimHelper
  settings$minstim <- appParams$minStim
  settings$maxstim <- appParams$maxStim
  settings$locs <- locs
  settings$locs$seen <- NA
  settings$locs$th <- NA
  return(settings)
}
# process search step
circleStep <- function(type, state, settings) {
  # present stimulus and obtain response
  onset <- format(Sys.time(), "%H:%M:%OS3")
  if(type == "height")
    sr <- height.step(state, settings)
  else
    sr <- circle.step(state, settings)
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
# Height estimation step
height.step <- function(state, settings) {
  idx <- which(is.na(settings$locs$seen))[1]
  state$makeStim <- settings$makeStimHelper(loc$x[idx], loc$y[idx], loc$size[idx])
  print(state)
  sr <- tryCatch(settings$stepf(state), error = function(e) NULL)
  state <- sr$state
  th <- settings$finalf(state)
  th <- ifelse(th > settings$minstim, settings$minstim, th)
  th <- ifelse(th < 0, 0, th)
  settings$locs$seen <- sr$resp$seen
  settings$locs$th <- th
  if(all(!is.na(settings$locs$seen))) {
    newLocs <- settings$locs[order(settings$locs$th, decreasing = TRUE),]
  }
  return(list(state = state, resp = sr$resp))
}
# Circle algorithm routines
circle.start <- function(level, nreps, stim) {
  return(list(
    level = level,
    nreps = nreps,
    stim = stim,
    responses = NULL))
}
circle.step <- function(state) {
  resp <- opiPresent(state$stim)
  state$responses <- c(state$responses, resp$seen)
  return(list(state = state, resp = resp))
}
circle.stop <- function(state)
  return(any(state$seen) || length(state$responses) == state$reps)
circle.final <- function(state)
  return(sum(!state$responses))