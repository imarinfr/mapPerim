enableKineticRunElements <- function()
  enableElements(c("close", "kinetic", "target", "ddb", "mode", "score", "size", "speed", "resolution", "offset", "tracking", "prior", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
disableKineticRunElements <- function()
  disableElements(c("close", "kinetic", "target", "ddb", "mode", "score", "size", "speed", "resolution", "offset", "tracking", "prior", "par3", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
# get locations from prior test
initAlgorithmKinetic <- function(subj, prior, ddb, mode, speed, resolution, offset, score, size, rmin, rmax, xmin, xmax, ymin, ymax) {
  priorPaths <- priorScotomaPaths(subj, getPriorTestLocations(subj, prior), score)
  kinetic <- lapply(priorPaths$paths, function(path)
    testPaths(path, mode, subj$eye, subj$bscx, subj$bscy, subj$age, subj$gh - subj$dbOffset,
              speed, resolution, offset, size, rmin, rmax, xmin, xmax, ymin, ymax))
  locs <- do.call(rbind, lapply(1:length(kinetic), function(scotoma) {
    return(do.call(rbind, lapply(kinetic[[scotoma]], function(kpath) {
      xymax <- xymin <- NULL
      if(!is.null(kpath$xymin)) xymin <- data.frame(xini = kpath$xymin$x[1], yini = kpath$xymin$y[1], scotoma = scotoma, direction = "min")
      if(!is.null(kpath$xymax)) xymax <- data.frame(xini = kpath$xymax$x[1], yini = kpath$xymax$y[1], scotoma = scotoma, direction = "max")
      return(rbind(xymin, xymax))
    })))
  }))
  locs$yend <- locs$xend <- NA
  locs$done <- FALSE
  return(list(subj = subj, rmin = rmin, rmax = rmax, xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
              ddb = ddb, mode = mode, speed = speed, resolution = resolution, offset = offset, score = score,
              r = priorPaths$r, paths = priorPaths$paths, kinetic = kinetic, locs = locs, res = data.frame()))
}
# generate test paths for kinetic perimetry
testPaths <- function(path, mode, eye, bscx, bscy, age, ddb, speed, resolution,
                      offset, size, rmin, rmax, xmin, xmax, ymin, ymax) {
  kinetic <- NULL
  if(eye == "L") {
    lims <- c(-xmax, -xmin)
    xmin <- lims[1]
    xmax <- lims[2]
  }
  if(mode == "normals") { # paths for normal kinetic perimetry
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
           xy$x^2 + xy$y^2 <= rmax^2)
# render normal kinetic path
normalKineticPath <- function(xyn, age, ddb, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax, step, size) {
  xymax <- xymin <- round(xyn[1, c("x", "y")], 2)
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
  xy <- round(xy[,c("x", "y")], 2)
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
sendKineticLocs <- function(locs) {
  msg <- paste(nrow(locs), paste(c(locs$xini, locs$yini, locs$scotoma, locs$direction),
                                 collapse = " "))
  ShinySender$push(title = "locs", message = msg)
}
# send locations to server
sendKineticPaths <- function(kinetic) {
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
  xini <- as.numeric(received[1])
  yini <- as.numeric(received[2])
  xend <- as.numeric(received[3])
  yend <- as.numeric(received[4])
  scotoma <- as.numeric(received[5])
  direction <- received[6]
  th <- as.numeric(received[7])
  time <- as.numeric(received[8])
  done <- as.logical(received[9])
  trackEvents <- ifelse(appParams$machine == "Compass", as.numeric(received[10]), NA)
  motorFails <- ifelse(appParams$machine == "Compass", as.numeric(received[11]), NA)
  pupild <- ifelse(appParams$machine == "Compass", as.numeric(received[12]), NA)
  onset <- received[13]
  return(data.frame(xini = xini, yini = yini, xend = xend, yend = yend,
                    scotoma = scotoma, direction = direction, th = th, time = time,
                    done = done, trackEvents = trackEvents, motorFails = motorFails,
                    pupild = pupild, tt = tt, tp = tp, onset = onset))
}
# show results of scotoma kinetic perimetry
plotKinetic <- function(alg, runParams, rmin, rmax, xmin, xmax, ymin, ymax) {
  scotomaCol <- "#FF000040"
  eye <- runParams$eye
  bscx <- runParams$bs$x
  bscy <- runParams$bs$y
  if(is.na(xmin) || is.na(xmax) || is.na(ymin) || is.na(ymax) || xmin > xmax || ymin > ymax)
    return(NULL)
  templatePlot(eye, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax)
  if(!is.null(alg)) {
    for(scotoma in 1:length(alg$paths)) {
      path <- alg$paths[[scotoma]]
      kinetic <- alg$kinetic[[scotoma]]
      midpath <- path$mid(seq(RMIN, RMAX, by = RES))
      if(eye == "L") path$poly <- affine(path$poly, mat = diag(c(-1, 1)))
      plot(path$poly, add = TRUE, col = scotomaCol, border = scotomaCol)
      if(alg$mode == "normals") {
        pts <- NULL
        for(kpath in kinetic) pts <- rbind(pts, kpath$xymin[1,], kpath$xymax[1,])
        pts <- unique(pts)
        locs <- alg$locs[alg$locs$scotoma == scotoma & alg$locs$done,]
        if(eye == "L") {
          pts$x <- -pts$x
          locs$xini <- -locs$xini
          locs$xend <- -locs$xend
        }
        for(i in 1:nrow(locs))
          lines(c(locs$xini[i], locs$xend[i]), c(locs$yini[i], locs$yend[i]), col = "red")
        points(locs$xend, locs$yend, pch = 19, col = "red")
        points(pts$x, pts$y, bg = "white", col = "black", pch = 21)
      } else {
        kinetic <- kinetic[[1]]
        locs <- alg$locs[alg$locs$scotoma == scotoma & alg$locs$done,]
        if(eye == "L") {
          kinetic$xymin$x <- -kinetic$xymin$x
          kinetic$xymax$x <- -kinetic$xymax$x
          locs$xini <- -locs$xini
          locs$xend <- -locs$xend
        }
        lines(kinetic$xymin$x, kinetic$xymin$y)
        lines(kinetic$xymax$x, kinetic$xymax$y)
        points(locs$xini, locs$yini, pch = 19, col = "red")
        points(locs$xend, locs$yend, pch = 19, col = "red")
      }
    }
  }
}
# parse results of scotoma kinetic perimetry
renderResultsKinetic <- function(trialRes, alg) {
  if(is.null(trialRes)) {
    level <- xyini <- xyend <- time <- ""
  } else {
    xyini <- paste0("(", round(trialRes$xini, 1), ", ", round(trialRes$yini, 1), ") degrees")
    xyend <- paste0("(", round(trialRes$xend, 1), ", ", round(trialRes$yend, 1), ") degrees")
    level <- trialRes$th
    time <- trialRes$time
  }
  if(is.null(alg))
    npoints <- npres <- 0
  else {
    npoints <- nrow(alg$locs)
    npres <- sum(alg$locs$done)
  }
  if(is.null(alg$res) || nrow(alg$res) == 0) {
    rtsd <- rtm <- ""
    tttxt <- tptxt <- "00:00"
  } else {
    # compute response time SD and mean
    rt <- alg$res$time[alg$res$done == TRUE]
    if(length(rt) > 1) { # can only calculate SD if there are more than 2 response times available
      rtm  <- round(mean(rt))
      rtsd <- round(sd(rt))
    } else rtsd <- rtm <- ""
    # calculate test time and pause time
    tttxt <- secsToMins(alg$res$tt[length(alg$res$tt)])  
    tptxt <- secsToMins(alg$res$tp[length(alg$res$tp)])
  }
  if(level != "") level <- paste(level, "dB")
  if(rtm != "") rtm <- paste(rtm, "ms")
  if(rtsd != "") rtsd <- paste(rtsd, "ms")
  # get state text
  txt <- paste("<strong>Stimulus from:</strong>", xyini, "<br/>")
  txt <- paste(txt, "<strong>Stimulus to:</strong>", xyend, "<br/>")
  txt <- paste(txt, "<strong>Level last seen:</strong>", level, "<br/><br/>")
  # Progress
  txt <- paste(txt, "<strong>Finished:</strong>", npres, "of", npoints)
  txt <- paste0(txt, " (", ifelse(npoints == 0, 0, round(100 * npres / npoints)), "%)<br/><br/>")
  # Response Times
  txt <- paste(txt, "<strong>Mean Response Time:</strong>", rtm, "<br/>")
  txt <- paste(txt, "<strong>SD of Response Time:</strong>", rtsd, "<br/>")
  # test time and pause time
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  return(HTML(txt))
}
# prepare results to save
prepareToSaveKinetic <- function(alg, appParams, runParams, tracking, tdate, ttime, comments) {
  dat <- data.frame(id = alg$subj$id, eye = runParams$eye, date = tdate, time = ttime, testType = "kinetic",
                    machine = appParams$machine, priorType = alg$subj$testType, priorDate = alg$subj$date,
                    priorTime = alg$subj$time, age = alg$subj$age, gh = alg$subj$gh, dbOffset = alg$ddb,
                    type = alg$subj$type, rmin = alg$rmin, rmax = alg$rmax,
                    xmin = alg$xmin, xmax = alg$xmax, ymin = alg$ymin, ymax = alg$ymax,
                    testMode = alg$mode, score = alg$score, speed = alg$speed, resolution = alg$resolution,
                    offset = alg$offset, presTime = appParams$presTime, respWin = appParams$presTime,
                    tracking = tracking, prlx = runParams$prl$x, prly = runParams$prl$y,
                    onhx = runParams$onh$x, onhy = runParams$onh$y,
                    bscx = alg$subj$bscx, bscy = alg$subj$bscy, npres = NA, 
                    respTimeMean = NA, respTimeSd = NA, duration = NA, pause = NA,
                    comments = comments)
  # test and pause time
  dat$duration <- secsToMins(alg$res$tt[length(alg$res$tt)])
  dat$pause <- secsToMins(alg$res$tp[length(alg$res$tp)])
  # compute response time SD and mean
  rt <- alg$res$time
  dat$respTimeMean <- round(mean(rt))
  dat$respTimeSd <- round(sd(rt))
  # number of presentations and responses below 150 ms and above 600 ms
  dat$npres <- nrow(alg$res)
  return(dat)
}