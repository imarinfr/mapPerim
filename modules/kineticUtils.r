enableKineticRunElements <- function()
  enableElements(c("close", "kinetic", "target", "ddb", "type", "score", "size", "speed", "resolution", "offset", "tracking", "prior", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
disableKineticRunElements <- function()
  disableElements(c("close", "kinetic", "target", "ddb", "type", "score", "size", "speed", "resolution", "offset", "tracking", "prior", "par3", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
# get locations from prior test
initAlgorithmKinetic <- function(subj, prior, type, speed, resolution, offset, score, size, rmin, rmax, xmin, xmax, ymin, ymax) {
  priorPaths <- priorScotomaPaths(subj, getPriorTestLocations(subj, prior), score, resolution)
  kinetic <- lapply(priorPaths$paths, function(path)
    testPaths(path, type, subj$eye, subj$bscx, subj$bscy, subj$age, subj$gh - subj$dbOffset,
              speed, resolution, offset, size, rmin, rmax, xmin, xmax, ymin, ymax))
  return(list(subj = subj, rmin = rmin, rmax = rmax, xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
              type = type, speed = speed, resolution = resolution, offset = offset, score = score,
              r = priorPaths$r, paths = priorPaths$paths, kinetic = kinetic, res = data.frame()))
}
# generate test paths for kinetic perimetry
testPaths <- function(path, type, eye, bscx, bscy, age, ddb, speed, resolution,
                      offset, size, rmin, rmax, xmin, xmax, ymin, ymax) {
  kinetic <- NULL
  if(eye == "L") {
    lims <- c(-xmax, -xmin)
    xmin <- lims[1]
    xmax <- lims[2]
  }
  if(type == "normals") { # paths for normal kinetic perimetry
    xyn <- path$midnorm(seq(RMIN + resolution, RMAX, by = resolution))
    xyn <- xyn[withinLimits(xyn, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax),]
    kinetic <- lapply(1:nrow(xyn), function(i)
      return(normalKineticPath(xyn[i,], age, ddb, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax, size, size)))
  } else # paths for edges kinetic perimetry
    kinetic[[1]] <- list(xymin = edgeKineticPath(path$minnorm, age, ddb, bscx, bscy, rmin, rmax,
                                                 xmin, xmax, ymin, ymax, -offset, size, size),
                         xymax = edgeKineticPath(path$maxnorm, age, ddb, bscx, bscy, rmin, rmax,
                                                 xmin, xmax, ymin, ymax, offset, size, size))
  kinetic[sapply(kinetic, is.null)] <- NULL
  return(kinetic)
}
withinLimits <- function(xy, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax)
  return(xy$x >= xmin & xy$x <= xmax &
           xy$y >= ymin & xy$y <= ymax &
           (xy$x - bscx)^2 + (xy$y - bscy)^2 >= rmin^2 &
           (xy$x - bscx)^2 + (xy$y - bscy)^2 <= rmax^2)
# render normal kinetic path
normalKineticPath <- function(xyn, age, ddb, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax, step, size) {
  xymax <- xymin <- xyn[1, c("x", "y")]
  xymax$size <- xymin$size <- size
  while(TRUE) {
    xynew <- data.frame(x = round(tail(xymin$x, 1) - step * xyn$nx, 2),
                        y = round(tail(xymin$y, 1) - step * xyn$ny, 2),
                        size = tail(xymin$size, 1))
    if(!withinLimits(xynew, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax) ||
       tail(xymin$y, 1) * xynew$y < 0) break
    xymin <- rbind(xymin, xynew)
  }
  while(TRUE) {
    xynew <- data.frame(x = round(tail(xymax$x, 1) + step * xyn$nx, 2),
                        y = round(tail(xymax$y, 1) + step * xyn$ny, 2),
                        size = tail(xymax$size, 1))
    if(!withinLimits(xynew, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax) ||
       tail(xymax$y, 1) * xynew$y < 0) break
    xynew$size <- tail(xymax$size, 1)
    xymax <- rbind(xymax, xynew)
  }
  xymin$th <- round(getMeanNormalSensitivity(xymin, age) + ddb, 1)
  xymax$th <- round(getMeanNormalSensitivity(xymax, age) + ddb, 1)
  if(nrow(xymin) == 1) xymin <- NULL
  if(nrow(xymax) == 1) xymax <- NULL
  kinetic <- list(xymin = xymin, xymax =  xymax)
  kinetic[sapply(kinetic, is.null)] <- NULL
  if(length(kinetic) == 0) kinetic <- NULL
  return(kinetic)
}
# render edge kinetic path
edgeKineticPath <- function(normal, age, ddb, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax, offset, step, size) {
  xy <- data.frame()
  r <- RMIN
  while(nrow(xy) == 0) {
    xy <- normal(r)
    r <- r + step
  }
  xy$x <- xy$x + offset * xy$nx
  xy$y <- xy$y + offset * xy$ny
  xy <- xy[,c("x", "y")]
  xy$size <- size
  while(TRUE) { # infinite loop
    dr <- optimize(function(dr) {
      xy <- normal(c(r, r + dr))
      if(nrow(xy) == 1) return(1000)
      x <- xy$x + offset * xy$nx
      y <- xy$y + offset * xy$ny
      return(abs(diff(x)^2 + diff(y)^2 - step^2))
    }, interval = c(0, 1))$minimum
    r <- r + dr
    xyiter <- normal(r)
    if(nrow(xyiter) == 0) break
    xynew <- data.frame(x = round(xyiter$x + offset * xyiter$nx, 2),
                        y = round(xyiter$y + offset * xyiter$ny, 2),
                        size = tail(xy$size, 1))
    if(tail(xy$y, 1) * xynew$y < 0) break
    xy <- rbind(xy, xynew)
  }
  xy <- xy[withinLimits(xy, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax),]
  xy$th <- round(getMeanNormalSensitivity(xy, age) + ddb, 1)
  return(xy)
}
# send locations to server
sendPathsKinetic <- function(kinetic) {
  msg <- paste(unlist(lapply(kinetic, function(kpaths) {
    return(lapply(kpaths, function(lpaths) {
      if(length(lpaths$xymin$x) > 0)
        msgmin <- paste(length(lpaths$xymin$x),
                        paste(c(lpaths$xymin$x, lpaths$xymin$y,
                                lpaths$xymin$size, lpaths$xymin$th), collapse = " "))
      else msgmin <- NULL
      if(length(lpaths$xymax$x) > 0)
        msgmax <- paste(length(lpaths$xymax$x),
                        paste(c(lpaths$xymax$x, lpaths$xymax$y,
                                lpaths$xymax$size, lpaths$xymax$th), collapse = " "))
      else msgmax <- NULL
      if(is.null(msgmin)) return(msgmax)
      if(is.null(msgmax)) return(msgmin)
      return(paste(msgmin, msgmax))
    }))
  })), collapse = " ")
  ShinySender$push(title = "paths", message = msg)
}
# parse results of scotoma kinetic perimetry
parseResultsKinetic <- function(received, tt, tp) {
  # TODO
}
# show results of scotoma kinetic perimetry
plotKinetic <- function(alg, runParams, rmin, rmax, xmin, xmax, ymin, ymax) {
  scotomaCol <- "#FF000040"
  eye <- runParams$eye
  bscx <- runParams$bs$x
  bscy <- runParams$bs$y
  templatePlot(eye, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax)
  if(!is.null(alg))
    for(scotoma in 1:length(alg$paths)) {
      path <- alg$paths[[scotoma]]
      kinetic <- alg$kinetic[[scotoma]]
      midpath <- path$mid(seq(RMIN, RMAX, by = RES))
      if(eye == "L") path$poly <- affine(path$poly, mat = diag(c(-1, 1)))
      plot(path$poly, add = TRUE, col = scotomaCol, border = scotomaCol)
      if(alg$type == "normals") {
        pts <- NULL
        for(kpath in kinetic) pts <- rbind(pts, kpath$xymin[1,], kpath$xymax[1,])
        pts <- unique(pts)
        points(pts$x, pts$y, bg = "white", col = "gray", pch = 21)
      } else {
        kinetic <- kinetic[[1]]
        if(eye == "L") {
          kinetic$xymin$x <- -kinetic$xymin$x
          kinetic$xymax$x <- -kinetic$xymax$x
        }
        lines(kinetic$xymin$x, kinetic$xymin$y)
        lines(kinetic$xymax$x, kinetic$xymax$y)
      }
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