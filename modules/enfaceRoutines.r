####################################
# Scotoma enface perimetry routines
####################################
# get test locations
receiveLocsEnface <- function(msg) {
  if(length(msg) < 1) return(NULL)
  msg <- as.numeric(strsplit(msg, split = " ")[[1]])
  nlocs <- msg[1]
  msg <- msg[-1] # remove setting parameters
  if(length(msg) != 4 * nlocs) return(NULL)
  return(data.frame(x = msg[c(1:nlocs)], y = msg[(nlocs + 1):(2 * nlocs)],
                    size = msg[(2 * nlocs + 1):(3 * nlocs)],
                    th = msg[(3 * nlocs + 1):(4 * nlocs)]))
}
# get test locations
receiveNewLocsEnface <- function(msg) {
  if(length(msg) < 1) return(NULL)
  msg <- as.numeric(strsplit(msg, split = " ")[[1]])
  return(msg)
}
# prepare test settings for scotoma enface perimetry
enfaceSetup <- function(appParams, pars, locs) {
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
  states <- initStates(pars$eye, pars$nreps, locs, makeStimHelper)
  settings <- initSettings(appParams, pars, locs)
  return(list(states = states, settings = settings))
}
# init states for enface perimetry
initStates <- function(eye, nreps, locs, makeStimHelper) {
  states <- NULL
  if(eye == "L") locs$x <- -locs$x
  for(loc in 1:nrow(locs))
    states[[loc]] <- enface.start(locs$x[loc], locs$y[loc], locs$size[loc],
                               locs$th[loc], nreps, makeStimHelper)
  return(states)
}
# init settings for enface perimetry
initSettings <- function(appParams, pars, locs) {
  settings <- pars
  settings$machine <- appParams$machine
  settings$respWin <- appParams$respWin
  settings$unfinished <- NULL
  return(settings)
}
# process enface perimetry step
enfaceStep <- function(states, settings) {
  # choose next location to test by growth pattern wave
  if(length(settings$unfinished) == 1)
    loc <- settings$unfinished
  else
    loc <- sample(settings$unfinished, 1)
  # present stimulus and obtain response
  onset <- format(Sys.time(), "%H:%M:%OS3")
  sr <- enface.step(states[[loc]])
  if(sr$resp$seen & substr(settings$machine, 1, 3) == "Sim")
    sr$resp$time <- round(runif(1, 300, settings$respWin))
  # patch: simulation for testing the algorithm
  if(settings$machine == "SimHenson")
    if(simulatedDamage(sr$state$x, sr$state$y)) {
      sr$resp$seen <- FALSE
      sr$state$responses[length(sr$state$responses)] <- FALSE
    }
  states[[loc]] <- sr$state
  if(enface.stop(sr$state))
    settings$unfinished <- settings$unfinished[-which(settings$unfinished == loc)]
  # wait times
  if(sr$resp$seen) Sys.sleep(runif(1, 500, 1000) / 1000) # TODO
  else Sys.sleep(500 / 1000) # TODO
  return(list(states = states, # updated state
              settings = settings,
              res = list(x = sr$state$x, y = sr$state$y, seen = sr$resp$seen, time = sr$resp$time,
                         level = enface.final(sr$state), th = sr$state$level, done = enface.stop(sr$state),
                         trackEvents = ifelse(settings$machine == "Compass", sr$resp$num_track_events, NA),
                         motorFails = ifelse(settings$machine == "Compass", sr$resp$num_motor_fails, NA),
                         pupild = ifelse(settings$machine == "Compass", sr$resp$pupil_diam, NA),
                         onset = onset)))
}
# enface perimetry algorithms
enface.start <- function(x, y, size, th, nreps, makeStimHelper) {
  stim <- makeStimHelper(x, y, size)(th)
  return(list(
    x = x, y = y, size = size, level = th,
    stim = stim,
    nreps = nreps,
    responses = NULL))
}
enface.step <- function(state) {
  resp <- opiPresent(state$stim)
  state$responses <- c(state$responses, resp$seen)
  return(list(state = state, resp = resp))
}
enface.stop <- function(state)
  return(any(state$responses) || length(state$responses) == state$nreps)
enface.final <- function(state)
  return(sum(state$responses) / length(state$responses))
# send test results to client
returnEnfaceResults <- function(res) {
  ShinyReceiver$push(title = "ENFACERESULT",
                     message = paste(res$x, res$y, res$seen, res$time, res$level, res$th, res$done,
                                     res$trackEvents, res$motorFails, res$pupild, res$onset))
}
# simulation for testing with SimHenson
simulatedDamage <- function(x, y) {
  psi1u <- -100
  psi2u <- -110
  psi1l <- 150
  psi2l <- 160
  psi <- loc2psi(data.frame(x = x, y = y))
  if((psi >= psi2u & psi <= psi1u) || (psi >= psi1l & psi <= psi2l)) return(TRUE)
  return(FALSE)
}