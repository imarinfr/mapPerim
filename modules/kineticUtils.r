enableKineticRunElements <- function()
  enableElements(c("close", "kinetic", "target", "ddb", "type", "score", "size", "speed", "resolution", "offset", "tracking", "prior", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
disableKineticRunElements <- function()
  disableElements(c("close", "kinetic", "target", "ddb", "type", "score", "size", "speed", "resolution", "offset", "tracking", "prior", "par3", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
# get locations from prior test
initAlgorithmKinetic <- function(subj, prior, type, speed, resolution, offset, score, size, rmin, rmax, xmin, xmax, ymin, ymax) {
  priorPaths <- priorScotomaPaths(subj, getPriorTestLocations(subj, prior), score, resolution)
  return(list(subj = subj, rmin = rmin, rmax = rmax, xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
              type = type, speed = speed, resolution = resolution, offset = offset, score = score,
              r = priorPaths$r, paths = priorPaths$paths, res = data.frame()))
}
# parse results of scotoma kinetic perimetry
parseResultsKinetic <- function(received, tt, tp) {
  # TODO
}
# show results of scotoma kinetic perimetry
plotKinetic <- function(alg, runParams, rmin, rmax, xmin, xmax, ymin, ymax) {
  d <- 5
  scotomaCol <- "#FF000040"
  eye <- runParams$eye
  if(eye == "R") bscx <- runParams$bs$x
  else bscx <- -runParams$bs$x
  bscy <- runParams$bs$y
  templatePlot(eye, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax)
  if(!is.null(alg))
    for(path in alg$paths) {
      plot(path$poly, add = TRUE, col = scotomaCol, border = scotomaCol)
      xyn <- path$midnorm(seq(RMIN + alg$resolution, RMAX, by = alg$resolution))
      for(i in 1:nrow(xyn))
        lines(c(xyn$x[i] - d * xyn$nx[i], xyn$x[i] + d * xyn$nx[i]),
              c(xyn$y[i] - d * xyn$ny[i], xyn$y[i] + d * xyn$ny[i]))
      lines(path$mid(seq(RMIN, RMAX, by = RES)), lwd = 2, col = "red")
    }
}
# parse results of scotoma kinetic perimetry
renderResultsKinetic <- function(trialRes, locs) {
  # TODO
}
# prepare results to save
prepareToSaveKinetic <- function(patient, appParams, runParams, nreps, gh, ddb, tracking, tdate, ttime, comments, res) {
  dat <- data.frame(id = patient$id, eye = runParams$eye, date = tdate, time = ttime,
                    testType = "kinetic", machine = appParams$machine, age = patient$age,
                    type = patient$type, nreps = nreps, gh = gh, dbOffset = ddb,
                    presTime = appParams$presTime, respWin = appParams$respWin,
                    guess = appParams$guess, priorSd = appParams$priorSd, tracking = tracking,
                    prlx = runParams$prl$x, prly = runParams$prl$y,
                    onhx = runParams$onh$x, onhy = runParams$onh$y,
                    bscx = ifelse(runParams$eye == "R", patient$odbscx, patient$osbscx),
                    bscy = ifelse(runParams$eye == "R", patient$odbscy, patient$osbscy),
                    npres = NA, respTimeMean = NA, respTimeSd = NA,
                    duration = NA, pause = NA, comments = comments)
  # test and pause time
  dat$duration <- secsToMins(res$tt[length(res$tt)])
  dat$pause <- secsToMins(res$tp[length(res$tp)])
  # compute response time SD and mean
  rt <- res$time[which(res$type == "N" & res$seen == TRUE)]
  dat$respTimeMean <- round(mean(rt))
  dat$respTimeSd <- round(sd(rt))
  # number of presentations and responses below 150 ms and above 600 ms
  dat$npres <- sum(res$type == "N")
  return(dat)
}