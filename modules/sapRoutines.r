#######################
# SAP routines
#######################
# prepare test settings
testSetup <- function(machine, appParams, pars, locs) {
  makeStimHelper <- function(x, y) {  # returns a function of (db,n)
    ff <- function(db, n) db + n
    body(ff) <- substitute({
      s <- list(x = x, y = y, size = appParams$size, level = dbTocd(db),
                duration = appParams$presTime, responseWindow = appParams$respWin)
      class(s) <- "opiStaticStimulus"
      return(s)
    }, list(x = x, y = y))
    return(ff)
  }
  # get the rest of algorithm-dependent parameters
  st <- initStates(pars$algorithm, appParams, locs)
  settings <- initSettings(machine, pars, makeStimHelper, st$domain, appParams, locs)
  return(list(states = st$states, settings = settings))
}
# create states and settings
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
                                prior = prior_pmf(domain, appParams$guess, appParams$priorSd),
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
# create states and settings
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
    settings$w <- locs$w
    settings$unfinished <- which(settings$w == 1)
    # make stimulus helper, locations waves, initial locations, and response window
    settings$makeStimHelper <- makeStimHelper
    settings$domain <- domain
    settings$minstim <- appParams$minStim
    settings$maxstim <- appParams$maxStim
    settings$nn <- findNeighbors(locs)
    settings$respWin <- appParams$respWin
  }
  return(settings)
}
# process test step
testStep <- function(states, settings) {
  # choose next location to test by growth pattern wave
  if(length(settings$unfinished) == 1)
    loc <- settings$unfinished
  else
    loc <- sample(settings$unfinished, 1, prob = 1 / (settings$w[settings$unfinished]^2))
  # update the makeStim with the most current response time
  states[[loc]]$makeStim <- settings$makeStimHelper(settings$x[loc], settings$y[loc])
  # present stimulus and obtain response
  onset <- format(Sys.time(), "%H:%M:%OS3")
  sr <- tryCatch(settings$stepf(states[[loc]]), error = function(e) NULL)
  if(is.null(sr)) return(NULL)
  if(sr$resp$seen & substr(settings$machine, 1, 3) == "Sim")
    sr$resp$time <- round(runif(1, 300, settings$respWin))
  states[[loc]] <- sr$state # update state
  # if location finished
  if(settings$stopf(states[[loc]])) {
    # remove terminated location from queue
    settings$unfinished <- settings$unfinished[-which(settings$unfinished == loc)]
    # update states and add the new locations for testing
    nl <- setupNewLocs(states, settings, loc)
    if(!is.null(nl)) {
      states <- nl$states
      settings$unfinished <- sort(c(settings$unfinished, nl$locs))
    }
  }
  th <- settings$finalf(states[[loc]])
  th <- ifelse(th > settings$minstim, settings$minstim, th)
  th <- ifelse(th < settings$maxstim, settings$maxstim, th)
  done <- settings$stopf(states[[loc]])
  level <- tail(sr$state$stimuli, 1)
  # wait times
  if(sr$resp$seen) Sys.sleep(runif(1, 500, 1000) / 1000)  # TODO
  return(list(states = states, # updated states
              settings = settings, # updated settings
              res = list(loc = loc, x = settings$x[loc], y = settings$y[loc], level = level,
                         seen = sr$resp$seen, time = sr$resp$time, done = done, th = round(th),
                         trackEvents = ifelse(settings$machine == "Compass", sr$resp$num_track_events, NA),
                         motorFails = ifelse(settings$machine == "Compass", sr$resp$num_motor_fails, NA),
                         pupild = ifelse(settings$machine == "Compass", sr$resp$pupil_diam, NA),
                         onset = onset)))
}
testCatchTrial <- function(settings, pars) {
  # return selected location with values for catch trial
  stim <- settings$makeStimHelper(pars$x, pars$y)(pars$db, 0)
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
# Create table of neighboring locations
findNeighbors <- function(locs) {
  if(nrow(locs) == 1) return(NULL)
  # obtain the vertices from Voronoi tessellation
  vertices <- do.call(rbind, lapply(tile.list(deldir(locs)), function(tt)
    return(data.frame(loc = tt$ptNum ,x = tt$x, y = tt$y))))
  nn <- do.call(rbind, lapply(1:max(vertices$loc), function(loc) {
    idx <- which(vertices$loc == loc)
    pntVertices <- vertices[idx,]
    nn <- rep(FALSE, max(vertices$loc))
    idx <- unique(vertices$loc[which(vertices$x %in% pntVertices$x & vertices$y %in% pntVertices$y)])
    sign(locs$y) != sign(locs$y[loc])
    nn[idx] <- TRUE
    # a location is not a neighbor of itself
    nn[loc] <- FALSE
    # locations that are not on the same hemifield (superior or inferior)
    # are not neigbhros
    nn[sign(locs$y) != sign(locs$y[loc])] <- FALSE
    return(nn)
  }))
  return(nn)
}
# open up new locations to test in the growth pattern
setupNewLocs <- function(states, settings, loc) {
  done <- sapply(states, function(s) settings$stopf(s))
  locs <- which(settings$nn[loc,] & !done)
  locs <- locs[!(locs %in% settings$unfinished)] # if they are already open, remove
  if(length(locs) == 0) return(NULL)
  # for each newly opened locations
  for(loc in locs) {
    # select unfinished neighboring locations and
    # calculate average threshold of finished neighboring
    est <- mean(sapply(which(settings$nn[loc,] & done), function(l) settings$finalf(states[[l]])))
    if(est < settings$maxstim) est <- settings$maxstim
    if(est > settings$minstim) est <- settings$minstim
    # for ZEST, create PMF based on the inherited est
    if(settings$algorithm == "ZEST")
      states[[loc]]$pdf <- prior_pmf(settings$domain, est, appParams$priorSd)
    # for staircase or full threshold, starting estimate is inherited est
    if(settings$algorithm == "staircase" | settings$algorithm == "FT")
      states[[loc]]$startingEstimate <- est
    # for MOCS, mid point of the MOCS algorithm is inherited est
    if(settings$algorithm == "MOCS") {
      pars <- MOCSpars(est, settings$domain, settings$algpar, settings$minstim)
      states[[loc]]$domain <- pars$domain
      states[[loc]]$estimate <- pars$guess
      states[[loc]]$series <- pars$series
      states[[loc]]$currentLevel <-pars$currentLevel
    }
  }
  return(list(states = states, locs = locs))
}
# send test results to client
returnResults <- function(res)
  ShinyReceiver$push(title = "RESULT",
                     message = paste(res$loc, res$x, res$y, res$level, res$seen, res$time, res$done,
                                     res$th, res$trackEvents, res$motorFails, res$pupild, res$onset))