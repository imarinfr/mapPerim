####################################
# Scotoma kinetic perimetry routines
####################################
# get kinetic paths
receiveKineticLocs <- function(msg) {
  if(length(msg) < 1) return(NULL)
  dat <- strsplit(msg, split = " ")[[1]]
  n <- as.numeric(dat[1])
  dat <- dat[2:length(dat)]
  locs <- data.frame(xini = as.numeric(dat[1:n]),
                     yini = as.numeric(dat[(n + 1):(2 * n)]),
                     scotoma = as.numeric(dat[(2 * n + 1):(3 * n)]),
                     direction = dat[(3 * n + 1):(4 * n)])
  return(locs)
}
# get kinetic paths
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
                                   th = dat[k + (3 * dat[k] + 1):(4 * dat[k])])
    k <- k + (4 * dat[k])
  }
  return(paths)
}
# prepare test settings for scotoma kinetic perimetry
kineticSetup <- function(appParams, eye, locs, paths) {
  # make stimulus helper, locations waves, initial locations, and response window
  makeStimHelper <- function(x, y, size) {  # returns a function of (db,n)
    ff <- function(db, n) db + n
    body(ff) <- substitute({
      s <- list(x = x, y = y, size = size, level = dbTocd(db, 10000 / pi),
                duration = appParams$presTime, responseWindow = appParams$presTime)
      class(s) <- "opiStaticStimulus"
      return(s)
    }, list(x = x, y = y, size = size))
    return(ff)
  }
  states <- initStates(eye, locs, paths, makeStimHelper)
  settings <- initSettings(appParams, eye, paths)
  return(list(states = states, settings = settings))
}
# init states for kinetic perimetry
initStates <- function(eye, locs, paths, makeStimHelper) {
  states <- NULL
  for(path in 1:length(paths)) {
    x <- paths[[path]]$x
    y <- paths[[path]]$y
    size <- paths[[path]]$size
    th <- paths[[path]]$th
    if(eye == "L") x <- -x
    states[[path]] <- kinetic.start(x, y, size, th, locs$scotoma[path], locs$direction[path], makeStimHelper)
  }
  return(states)
}
# init settings for kinetic perimetry
initSettings <- function(appParams, eye, paths) {
  return(list(eye = eye, machine = appParams$machine,
              respWin = appParams$presTime, unfinished = 1:length(paths)))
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
  states[[path]] <- kinetic.step(states[[path]])
  if(kinetic.stop(sr$state))
    settings$unfinished <- settings$unfinished[-which(settings$unfinished == path)]
  endpos <- kinetic.final(states[[path]])
  return(list(states = states, # updated state
              settings = settings,
              res = list(xini = states[[path]]$x[1], yini = states[[path]]$y[1],
                         xend = endpos$xend, yend = endpos$yend, scotoma = states[[path]]$scotoma,
                         direction = states[[path]]$direction, th = states[[path]]$response$th,
                         time = states[[path]]$response$time, done = kinetic.stop(states[[path]]),
                         trackEvents = ifelse(settings$machine == "Compass", sr$resp$num_track_events, NA),
                         motorFails = ifelse(settings$machine == "Compass", sr$resp$num_motor_fails, NA),
                         pupild = ifelse(settings$machine == "Compass", sr$resp$pupil_diam, NA),
                         onset = onset)))
}
# kinetic perimetry algorithms
kinetic.start <- function(x, y, size, th, scotoma, direction, makeStimHelper) {
  stim <- lapply(1:length(x), function(i) makeStimHelper(x[i], y[i], size[i])(th[i]))
  return(list(
    x = x, y = y, size = size, level = th,
    scotoma = scotoma, direction = direction,
    stim = stim, response = NULL))
}
kinetic.step <- function(state) {
  for(i in 1:length(state$stim)) {
    resp <- opiPresent(state$stim[[i]])
    if(resp$seen) break
  }
  state$response <- list(x = state$x[i], y = state$y[i],
                         size = state$size[i], th = state$level[i],
                         time = (i - 1) * state$stim[[i]]$duration + resp$time)
  return(state)
}
kinetic.stop <- function(state)
  return(TRUE)
kinetic.final <- function(state)
  return(list(xend = state$response$x, yend = state$response$y))
# send test results to client
returnKineticResults <- function(res)
  ShinyReceiver$push(title = "KINETICRESULT",
                     message = paste(res$xini, res$yini, res$xend, res$yend, res$scotoma,
                                     res$direction, res$th, res$time, res$done,
                                     res$trackEvents, res$motorFails, res$pupild, res$onset))