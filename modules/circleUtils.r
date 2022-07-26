enableCircleRunElements <- function()
  enableElements(c("close", "height", "circle", "circles", "nreps", "ddb", "gh", "target", "tracking", "radius1", "radius2", "radius3", "n1", "n2", "n3", "size1", "size2", "size3"))
disableCircleRunElements <- function()
  disableElements(c("close", "height", "circle", "circles", "nreps", "ddb", "gh", "target", "tracking", "radius1", "radius2", "radius3", "n1", "n2", "n3", "size1", "size2", "size3"))
# generate test locations for height estimate
generateHeightTestLocations <- function(size, est, runParams) {
  eye <- runParams$eye
  bsx <- runParams$bs$x
  bsy <- runParams$bs$y
  r <- 6
  ang <- pi / 180 * c(0, 180, 90, 270, 45, 135, 225, 315)
  locs <- data.frame(x = round(r * cos(ang) + bsx, 2), y = round(r * sin(ang) + bsy, 2),
                     size = size, level = NA, th = round(est, 1), seen = NA, done = FALSE)
  if(eye == "L") locs$x <- -locs$x
  return(locs)
}
# generate test locations for height estimate
generateCircleTestLocations <- function(circles, r1, r2, r3, n1, n2, n3, s1, s2, s3, runParams, age, ddb) {
  eye <- runParams$eye
  bsx <- runParams$bs$x
  bsy <- runParams$bs$y
  # we generate locations on a polygon with separation approx sep between points
  r <- rep(r1, n1)
  theta <- seq(-pi, pi, length.out = n1 + 1)[1:n1]
  circle <- rep(1, n1)
  size <- rep(s1, n1)
  if(circles > 1) {
    r <- c(r, rep(r2, n2))
    theta <- c(theta, seq(-pi, pi, length.out = n2 + 1)[1:n2])
    circle <- c(circle, rep(2, n2))
    size <- c(size, rep(s2, n2))
  }
  if(circles > 2) {
    r <- c(r, rep(r3, n3))
    theta <- c(theta, seq(-pi, pi, length.out = n3 + 1)[1:n3])
    circle <- c(circle, rep(3, n3))
    size <- c(size, rep(s3, n3))
  }
  locs <- data.frame(x = round(r * cos(theta) + bsx, 2),
                     y = round(r * sin(theta) + bsy, 2),
                     circle = circle,
                     size = size)
  locs$level <- NA
  locs$th <- round(getMeanNormalSensitivity(locs, age) + ddb, 1)
  locs$seen <- NA
  locs$done <- FALSE
  if(eye == "L") locs$x <- -locs$x
  return(locs)
}
# send generated circle locations
sendCircleLocs <- function(locs) {
  msg <- paste(c(nrow(locs), locs$x, locs$y, locs$size, locs$th), collapse = " ")
  ShinySender$push(title = "locs", message = msg)
}
# parse results
parseCircleResults <- function(runType, received, tt, tp) {
  x <- as.numeric(received[1])
  y <- as.numeric(received[2])
  seen <- as.logical(received[3])
  time <- as.numeric(received[4])
  level <- as.numeric(received[5])
  th <- as.numeric(received[6])
  done <- as.logical(received[7])
  trackEvents <- ifelse(appParams$machine == "Compass", as.numeric(received[8]), NA)
  motorFails <- ifelse(appParams$machine == "Compass", as.numeric(received[9]), NA)
  pupild <- ifelse(appParams$machine == "Compass", as.numeric(received[10]), NA)
  onset <- received[11]
  return(data.frame(x = x, y = y, seen = seen, time = time, level = level, th = th,
                    done = done, trackEvents = trackEvents, motorFails = motorFails,
                    pupild = pupild, tt = tt, tp = tp, onset = onset))
}
# generate the plot with results
circleResPlot <- function(locs, runParams, runType, nreps) {
  ellipseColor <- "gray92"
  eye <- runParams$eye
  if(eye == "R") bsx <- runParams$bs$x
  else bsx <- -runParams$bs$x
  bsy <- runParams$bs$y
  templatePlotCircle(eye)
  draw.ellipse(bsx, bsy, 2.75, 3.75, col = ellipseColor, border = ellipseColor)
  if(!is.null(locs)) {
    if(runType == "H") heightPlot(locs, eye)
    if(runType == "C") circlePlot(locs, eye, nreps)
  }
}
# plot results from circle perimetry
heightPlot <- function(locs, eye) {
  cexSmall <- 0.5
  cols <- rep("gray25", nrow(locs))
  cols[!locs$seen] <- "red"
  if(eye == "L") locs$x <- -locs$x
  isna <- is.na(locs$seen)
  if(any(isna)) points(locs$x[isna], locs$y[isna], pch = 19, cex = cexSmall, col = "gray75")
  if(any(!isna)) text(locs$x[!isna], locs$y[!isna], locs$level[!isna], col = cols, font = 2)
}
# plot results from circle perimetry
circlePlot <- function(locs, eye, nreps) {
  cexSmall <- 0.5
  cexMedium <- 0.75
  cexBig <- 1.25
  if(eye == "L") locs$x <- -locs$x
  isna <- is.na(locs$seen)
  if(any(isna)) points(locs$x[isna], locs$y[isna], pch = 19, cex = cexSmall, col = "gray75")
  if(any(!isna)) {
    seen <- !isna & !is.na(locs$level) & locs$level == 1
    notSeen <- !isna & !is.na(locs$level) & locs$level < 1
    if(any(seen)) points(locs$x[seen], locs$y[seen], pch = 19, cex = cexSmall, col = "gray25")
    if(any(notSeen)) {
      locs <- locs[notSeen,]
      done <- locs$done
      cols <- rep("#FDAE61", nrow(locs))
      cols[locs$level == 0] <- "#A50026"
      points(locs$x[!done], locs$y[!done], pch = 19, cex = cexMedium,  col = cols[!done])
      points(locs$x[done], locs$y[done], pch = 19, cex = cexBig,  col = cols[done])
    }
  }
}
# template of the plot to show
templatePlotCircle <- function(eye, xlim = c(-5, 30), ylim = c(-20, 15),
                               expf = 1.05, lty = 1, lwd = 1,
                               bg = "white", ps = 9, linCol = "lightgray",
                               new = FALSE) {
  rad <- 1.5
  par(mar = c(0, 0, 0, 0), bg = bg, ps = ps, new = new)
  if(eye == "L") xlim <- xlim[2:1]
  r <- 30
  plot(0, 0, typ = "n", xlim = expf * xlim, ylim = expf * ylim, asp = 1,
       axes = FALSE, ann = FALSE, bty = "n")
  lines(c(xlim[1], -rad), c(0, 0), col = linCol, lty = lty, lwd = lwd)
  lines(c(rad, xlim[2]), c(0, 0), col = linCol, lty = lty, lwd = lwd)
  lines(c(0, 0), c(ylim[1], -rad), col = linCol, lty = lty, lwd = lwd)
  lines(c(0, 0), c(rad, ylim[2]), col = linCol, lty = lty, lwd = lwd)
  text(expf * xlim[1], 0, xlim[1], adj = c(1, 0.5), col = linCol)
  text(expf * xlim[2], 0, xlim[2], adj = c(0, 0.5), col = linCol)
  text(0, expf * ylim[1], ylim[1], adj = c(0.5, 1), col = linCol)
  text(0, expf * ylim[2], ylim[2], adj = c(0.5, 0), col = linCol)
  draw.circle(0, 0, rad, border = linCol, lwd = lwd)
  l <- 10
  ang <- seq(0, 2 * pi, length.out = 100)
  while(l <= r) {
    x <- sapply(ang, function(a) l * cos(a))
    y <- sapply(ang, function(a) l * sin(a))
    y[x < xlim[1] | x > xlim[2]] <- NA
    x[x < xlim[1] | x > xlim[2]] <- NA
    x[y < ylim[1] | y > ylim[2]] <- NA
    y[y < ylim[1] | y > ylim[2]] <- NA
    lines(x, y, col = linCol, lty = lty, lwd = lwd)
    l <- l + 10
  }
}
# render results
renderCircleResult <- function(trialRes, res, npoints, runType) {
  if(is.null(trialRes)) {
    seentxt <- level <- x <- y <- time <- ""
  } else {
    x <- trialRes$x
    y <- trialRes$y
    if(runType == "C") level <- trialRes$th
    if(runType == "H") level <- trialRes$level
    time <- trialRes$time
    seen <- trialRes$seen
    seentxt <- paste("Stimulus")
    if(seen) {
      seentxt <- paste(seentxt, "<strong>seen</strong>", "in", time, "ms")
    } else
      seentxt <- paste(seentxt, "<strong>not seen</strong>")
  }
  if(is.null(res)) {
    rtsd <- rtm <- ""
    nfinished <- npres <- nseen <- fp <- fpt <- fpp <- fn <- fnt <- fnp <- 0
    tttxt <- tptxt <- "00:00"
  } else {
    npres <- length(res$seen)
    nfinished <- sum(res$done)
    if(runType == "C") nseen <- sum(res$level > 0)
    if(runType == "H") nseen <- sum(res$seen)
    # compute response time SD and mean
    rt <- res$time[res$seen == TRUE]
    if(length(rt) > 1) { # can only calculate SD if there are more than 2 response times available
      rtm  <- round(mean(rt))
      rtsd <- round(sd(rt))
    } else rtsd <- rtm <- ""
    # calculate test time and pause time
    tttxt <- secsToMins(res$tt[length(res$tt)])  
    tptxt <- secsToMins(res$tp[length(res$tp)])
  }
  if(x != "") x <- paste(x, "degrees")
  if(y != "") y <- paste(y, "degrees")
  if(level != "") level <- paste(level, "dB")
  if(rtm != "") rtm <- paste(rtm, "ms")
  if(rtsd != "") rtsd <- paste(rtsd, "ms")
  # get state text
  txt <- paste("<strong>Stimulus x:</strong>", x, "<br/>")
  txt <- paste(txt, "<strong>Stimulus y:</strong>", y, "<br/>")
  txt <- paste(txt, "<strong>Level:</strong>", level, "<br/><br/>")
  txt <- paste0(txt, seentxt, "<br/><br/>")
  # Progress
  txt <- paste(txt, "<strong>Seen:</strong>", nseen, "<br/>")
  txt <- paste(txt, "<strong>Presentations:</strong>", npres, "<br/>")
  if(!is.null(runType) && runType == "C") {
    txt <- paste(txt, "<strong>Finished:</strong>", nfinished, "of", npoints)
    txt <- paste0(txt, " (", round(100 * nfinished / npoints), "%)<br/>")
  } else txt <- paste0(txt, "<br/>")
  # Response Times
  txt <- paste(txt, "<strong>Mean Response Time:</strong>", rtm, "<br/>")
  txt <- paste(txt, "<strong>SD of Response Time:</strong>", rtsd, "<br/>")
  # test time and pause time
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  return(HTML(txt))
}
# prepare results to save
prepareToSaveCircle <- function(patient, appParams, runParams, circles, nreps, gh, ddb, 
                                radius1, n1, size1, radius2, n2, size2, radius3, n3, size3,
                                tracking, tdate, ttime, comments, res) {
  dat <- data.frame(id = patient$id, eye = runParams$eye, date = tdate, time = ttime,
                    testType = "circle", machine = appParams$machine, age = patient$age,
                    type = patient$type, circles = circles, nreps = nreps, gh = gh, dbOffset = ddb,
                    radius1 = radius1, n1 = n1, size1 = size1,
                    radius2 = ifelse(circles > 1, radius2, NA), n2 = ifelse(circles > 1, n2, NA),
                    size2 = ifelse(circles > 1, size2, NA),
                    radius3 = ifelse(circles > 2, radius3, NA), n3 = ifelse(circles > 2, n3, NA),
                    size3 = ifelse(circles > 2, size3, NA),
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
  dat$respTimeMean <- round(mean(res$time))
  dat$respTimeSd <- round(sd(res$time))
  # number of presentations and responses below 150 ms and above 600 ms
  dat$npres <- sum(res$type == "N")
  return(dat)
}