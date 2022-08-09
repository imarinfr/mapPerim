####################################
# Scotoma kinetic perimetry routines
####################################
# get test locations
receiveKineticPaths <- function(msg) {
  if(length(msg) < 1) return(NULL)
  dat <- as.numeric(strsplit(msg, split = " ")[[1]])
  paths <- list()
  k <- 0
  pathnum <- 0
  while(k < length(dat)) {
    k <- k + 1
    pathnum <- pathnum + 1
    paths[[pathnum]] <- data.frame(x = dat[k + 1:dat[k]],
                                   y = dat[k + (dat[k] + 1):(2 * dat[k])],
                                   size = dat[k + (2 * dat[k] + 1):(3 * dat[k])],
                                   size = dat[k + (3 * dat[k] + 1):(4 * dat[k])])
    k <- k + (4 * dat[k])
  }
  return(paths)
}
# prepare test settings for scotoma kinetic perimetry
kineticSetup <- function(appParams, pars, paths) {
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
  states <- initStates(pars$eye, pars$nreps, paths, makeStimHelper)
  settings <- initSettings(appParams, pars, paths)
  return(list(states = states, settings = settings))
}
# init states for kinetic perimetry
initStates <- function(eye, nreps, paths, makeStimHelper) {
  states <- NULL
  for(path in 1:length(paths)) {
    x <- paths[[path]]$x
    y <- paths[[path]]$y
    size <- paths[[path]]$size
    if(eye == "L") x <- -x
    states[[path]] <- kinetic.start(x, y, size, th, makeStimHelper)
  }
  return(states)
}
# init settings for kinetic perimetry
initSettings <- function(appParams, pars, paths) {
  settings <- pars
  settings$machine <- appParams$machine
  settings$respWin <- appParams$presTime
  settings$unfinished <- 1:length(paths)
  return(settings)
}
# process kinetic perimetry step
kineticStep <- function(states, settings) {
  # choose next location to test by growth pattern wave
  if(length(settings$unfinished) == 1)
    path <- settings$unfinished
  else
    path <- sample(settings$unfinished, 1)
  # present stimulus and obtain response
  onset <- format(Sys.time(), "%H:%M:%OS3")
  sr <- kinetic.step(states[[path]])
  states[[path]] <- sr$state
  if(kinetic.stop(sr$state))
    settings$unfinished <- settings$unfinished[-which(settings$unfinished == path)]
  return(list(states = states, # updated state
              settings = settings,
              res = list(x = sr$state$x, y = sr$state$y,
                         time = sr$resp$time, onset = onset)))
}
# kinetic perimetry algorithms
kinetic.start <- function(x, y, size, th, makeStimHelper) {
  stim <- lapply(1:length(x), function(i) makeStimHelper(x, y, size)(th))
  return(list(
    x = x, y = y, size = size, level = th,
    stim = stim, response = NULL))
}
kinetic.step <- function(state) {
  resp <- opiPresent(state$stim)
  state$responses <- c(state$responses, resp$seen)
  return(list(state = state, resp = resp))
}
kinetic.stop <- function(state)
  return(length(state$responses) == state$nreps)
kinetic.final <- function(state)
  return(sum(state$responses) / length(state$responses))
# send test results to client
returnKineticResults <- function(res)
  ShinyReceiver$push(title = "KINETICRESULT",
                     message = paste(res$x, res$y, res$seen, res$time, res$level, res$th, res$done,
                                     res$trackEvents, res$motorFails, res$pupild, res$onset))