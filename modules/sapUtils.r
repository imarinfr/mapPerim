enableElements <- function(ids) lapply(ids, enable)
disableElements <- function(ids) lapply(ids, disable)
enableRunElements <- function()
  enableElements(c("close", "fovea", "run", "grid", "perimetry", "algorithm", "xfix", "target", "tracking"))
disableRunElements <- function()
  disableElements(c("close", "fovea", "run", "grid", "perimetry", "algorithm", "xfix", "target", "tracking", "save", "cancel"))
# parse results
parseResults <- function(received, type, tt, tp) {
  loc <- as.numeric(received[1])
  x <- as.numeric(received[2])
  y <- as.numeric(received[3])
  level <- as.numeric(received[4])
  seen <- as.logical(received[5])
  time <- as.numeric(received[6])
  done <- as.logical(received[7])
  th <- as.numeric(received[8])
  if(th < appParams$maxStim) th <- appParams$maxStim
  th <- ifelse(th == appParams$maxStim && done && !seen, -2, th)
  trackEvents <- ifelse(appParams$machine == "Compass", as.numeric(received[9]), NA)
  motorFails <- ifelse(appParams$machine == "Compass", as.numeric(received[10]), NA)
  pupild <- ifelse(appParams$machine == "Compass", as.numeric(received[11]), NA)
  onset <- received[12]
  return(data.frame(loc = loc, x = x, y = y, level = level, type = type,
                    seen = seen, time = time, done = done,
                    trackEvents = trackEvents, motorFails = motorFails,
                    pupild = pupild, th = th, tt = tt, tp = tp, onset = onset))
}
# generate plot with test results
sapResPlot <- function(res, locs, runParams, foveadb) {
  if(is.null(locs)) return(NULL)
  ptcex <- 0.5
  alpha <- "CC"
  bglum <- 0.25
  eye <- runParams$eye
  if(eye == "R") bscx <- runParams$bs$x
  else bscx <- -runParams$bs$x
  bscy <- runParams$bs$y
  templatePlotSap(locs, eye, bg = paste0("gray", round(100 * bglum)),
               linCol = "gray50", ellipseColor = "gray10", bsx = bscx, bsy = bscy)
  # unfinished symbols are presented in gray, finished symbols in black
  cols <- brewer.pal(8, "Dark2")[1:max(locs$w, na.rm = TRUE)]
  cols[1] <- "#FFFFFF"
  cols <- paste0(cols, alpha)
  fovcol <- paste0("#FFFFFF", alpha)
  if(!is.null(res)) {
    # show current result
    if(res$type == "F") {
      col <- fovcol
      cex <- 0
    } else {
      if(eye == "L") res$x <- -res$x
      col <- cols[locs$w[res$loc]]
      locs <- locs[-res$loc,]
      cex <- ptcex
    }
    ccol <- (appParams$minStim - res$level) / (appParams$minStim - appParams$maxStim) * (1 - 1.5 * bglum) + 1.5 * bglum
    ccol <- paste0(gray(ccol), alpha)
    draw.circle(res$x, res$y, radius = res$size / 2, col = ccol, border = NA)
    points(res$x, res$y, pch = 19, cex = cex, col = col)
  }
  text(0, 0, foveadb, col = fovcol, font = 2)
  isna <- is.na(locs$th)
  if(any(isna))  points(locs$x[isna], locs$y[isna], pch = 19, cex = ptcex, col = cols[locs$w[isna]])
  if(any(!isna)) text(locs$x[!isna], locs$y[!isna], locs$th[!isna], col = cols[locs$w[!isna]], font = 2)
}
# template of the plot to show
templatePlotSap <- function(locs, eye, expf = 1.05, lty = 1, lwd = 1,
                            bg = "white", ps = 9, linCol = "lightgray",
                            bsx = 15, bsy = -3, ellipseColor = "gray92",
                            new = FALSE) {
  rad <- 1.5
  par(mar = c(0, 0, 0, 0), bg = bg, ps = ps, new = new)
  if(eye == "L") bsx <- -bsx
  xlim <- c(-30, 30)
  ylim <- c(-30, 30)
  if(!all(is.na(locs$x))) {
    if(min(locs$x, na.rm = TRUE) < xlim[1]) xlim[1] <- min(locs$x, na.rm = TRUE)
    if(max(locs$x, na.rm = TRUE) > xlim[2]) xlim[2] <- max(locs$x, na.rm = TRUE)
  }
  if(!all(is.na(locs$y))) {
    if(min(locs$y, na.rm = TRUE) < ylim[1]) ylim[1] <- min(locs$y, na.rm = TRUE)
    if(max(locs$y, na.rm = TRUE) > ylim[2]) ylim[2] <- max(locs$y, na.rm = TRUE)
  }
  xlim <- 10 * sign(xlim) * ceiling(abs(xlim / 10))
  ylim <- 10 * sign(ylim) * ceiling(abs(ylim / 10))
  r <- max(c(xlim, ylim))
  plot(0, 0, typ = "n", xlim = expf * xlim, ylim = expf * ylim, asp = 1,
       axes = FALSE, ann = FALSE, bty = "n")
  draw.ellipse(bsx, bsy, 2.75, 3.75, col = ellipseColor, border = ellipseColor)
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
# prepare a false positive trial
falsePositivePars <- function(locs, eye) {
  db <- 50
  # generate an invisible stimulus
  loc <- sample(1:nrow(locs), 1)
  x <- ifelse(eye == "L", -locs$x[loc], locs$x[loc])
  y <- locs$y[loc]
  return(data.frame(loc = loc, x = x, y = y, db = db))
}
# prepare a false negative trial
falseNegativePars <- function(locs, res, eye) {
  # keep only the dimmest stimulus and select one at random
  res <- res[res$type == "N" & res$seen & res$level >= 20, c("x", "y", "level")]
  if(nrow(res) == 0) return(NULL)
  ur <- unique(res[,c("x", "y")])
  for(i in 1:nrow(ur))
    res$db[i] <- min(res$level[which(res$x == ur$x[i] & res$y == ur$y[i])])
  res <- unique(res[,c("x", "y", "db")])
  idx <- sample(1:nrow(res), 1)
  db <- ifelse(res$db[idx] < 5, 0, res$db[idx] - 5) # TODO criterion. So far, I subtract 5 db
  x <- res$x[idx]
  y <- res$y[idx]
  if(eye == "L") locs$x <- -locs$x
  loc <- which(locs$x == x & locs$y == y)
  # generate a very visible stimulus
  return(data.frame(loc = loc, x = x, y = y, db = db))
}
# prepare test results to show next to the plot
renderResult <- function(trialRes, res, npoints) {
  if(is.null(trialRes)) {
    seentxt <- level <- x <- y <- time <- ""
  } else {
    x <- trialRes$x
    y <- trialRes$y
    level <- trialRes$level
    time <- trialRes$time
    seen <- trialRes$seen
    if(trialRes$type == "N" | trialRes$type == "F")
      seentxt <- paste("Stimulus")
    else if(trialRes$type == "FP")
      seentxt <- paste("FP trial")
    else if(trialRes$type == "FN")
      seentxt <- paste("FN trial")
    if(seen) {
      seentxt <- paste(seentxt, "<strong>seen</strong>", "in", time, "ms")
    } else
      seentxt <- paste(seentxt, "<strong>not seen</strong>")
  }
  if(sum(res$type == "N") == 0) {
    rtsd <- rtm <- ""
    npres <- nfinished <- fp <- fpt <- fpp <- fn <- fnt <- fnp <- 0
    tttxt <- tptxt <- "00:00"
  } else {
    npres <- sum(res$type == "N")
    nfinished <- sum(res$type == "N" & res$done)
    # compute false positives and negatives
    fp  <- sum(res$type == "FP" & res$seen)
    fpt <- sum(res$type == "FP")
    fpp <- ifelse(fpt == 0, 0, round(100 * fp / fpt))
    fn  <- sum(res$type == "FN" & !res$seen)
    fnt <- sum(res$type == "FN")
    fnp <- ifelse(fnt == 0, 0, round(100 * fn / fnt))
    # compute response time SD and mean
    rt <- res$time[which(res$type == "N" & res$seen == TRUE)]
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
  # False positives and negatives
  txt <- paste(txt, "<strong>False Positives:</strong>", fp, "of", fpt)
  txt <- paste0(txt, " (", fpp, "%)<br/>")
  txt <- paste(txt, "<strong>False Negatives:</strong>", fn, "of", fnt)
  txt <- paste0(txt, " (", fnp, "%)<br/><br/>")
  # Response Times
  txt <- paste(txt, "<strong>Mean Response Time:</strong>", rtm, "<br/>")
  txt <- paste(txt, "<strong>SD of Response Time:</strong>", rtsd, "<br/><br/>")
  # Progress
  txt <- paste(txt, "<strong>Finished:</strong>", nfinished, "of", npoints)
  txt <- paste0(txt, " (", round(100 * nfinished / npoints), "%)<br/>")
  txt <- paste(txt, "<strong>Presentations:</strong>", npres, "<br/><br/>")
  # test time and pause time
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  txt <- paste0(txt, "<br/>")
  return(HTML(txt))
}
# prepare results to save
prepareToSaveSap <- function(patient, appParams, algorithm, grid, runParams, tracking,
                             tdate, ttime, comments, res, foveadb) {
  dat <- data.frame(id = patient$id, eye = runParams$eye, date = tdate, time = ttime,
                    testType = "sap", machine = appParams$machine,
                    age = patient$age, type = patient$type,
                    grid = grid, algorithm = algorithm, size = appParams$size,
                    presTime = appParams$presTime, respWin = appParams$respWin,
                    minStim = appParams$minStim, maxStim = appParams$maxStim,
                    stopType = ifelse(algorithm == "ZEST", appParams$stopType, ""),
                    stopValue = ifelse(algorithm == "ZEST", appParams$stopValue, ""),
                    maxSeen = ifelse(algorithm == "ZEST", appParams$maxSeen, ""),
                    minNotSeen = ifelse(algorithm == "ZEST", appParams$minNotSeen, ""),
                    stimChoice = ifelse(algorithm == "ZEST", appParams$stimChoice, ""),
                    guess = appParams$guess, priorSd = appParams$priorSd, tracking = tracking,
                    prlx = runParams$prl$x, prly = runParams$prl$y,
                    onhx = runParams$onh$x, onhy = runParams$onh$y,
                    bscx = ifelse(runParams$eye == "R", patient$odbscx, patient$osbscx),
                    bscy = ifelse(runParams$eye == "R", patient$odbscy, patient$osbscy),
                    fp = NA, fpt = NA, fpr = NA, fn = NA, fnt = NA, fnr = NA,
                    npres = NA, respTimeMean = NA, respTimeSd = NA,
                    duration = NA, pause = NA, comments = comments, foveadb = NA)
  # test and pause time
  dat$duration <- secsToMins(res$tt[length(res$tt)])
  dat$pause <- secsToMins(res$tp[length(res$tp)])
  # false positive and false negatives
  dat$fp  <- sum(res$type == "FP" & res$seen)
  dat$fpt <- sum(res$type == "FP")
  dat$fpr <- ifelse(dat$fpt == 0, 0, dat$fp / dat$fpt)
  dat$fn  <- sum(res$type == "FN" & !res$seen)
  dat$fnt <- sum(res$type == "FN")
  dat$fnr <- ifelse(dat$fnt == 0, 0, dat$fn / dat$fnt)
  # compute response time SD and mean
  rt <- res$time[which(res$type == "N" & res$seen == TRUE)]
  dat$respTimeMean <- round(mean(rt))
  dat$respTimeSd <- round(sd(rt))
  # number of presentations and responses below 150 ms and above 600 ms
  dat$npres <- sum(res$type == "N")
  if(!is.na(foveadb)) dat$foveadb <- foveadb
  return(dat)
}
# generate plot with test results
sapPlot <- function(res, locs, runParams, foveadb) {
  if(is.null(locs)) return(NULL)
  ptcex <- 0.5
  alpha <- "CC"
  bglum <- 0.25
  eye <- runParams$eye
  if(eye == "R") bscx <- runParams$bs$x
  else bscx <- -runParams$bs$x
  bscy <- runParams$bs$y
  templatePlotSap(locs, eye, bg = paste0("gray", round(100 * bglum)),
                  linCol = "gray50", ellipseColor = "gray10", bsx = bscx, bsy = bscy)
  # unfinished symbols are presented in gray, finished symbols in black
  cols <- brewer.pal(8, "Dark2")[1:max(locs$w, na.rm = TRUE)]
  cols[1] <- "#FFFFFF"
  cols <- paste0(cols, alpha)
  fovcol <- paste0("#FFFFFF", alpha)
  if(!is.null(res)) {
    # show current result
    if(res$type == "F") {
      col <- fovcol
      cex <- 0
    } else {
      if(eye == "L") res$x <- -res$x
      col <- cols[locs$w[res$loc]]
      locs <- locs[-res$loc,]
      cex <- ptcex
    }
    ccol <- (appParams$minStim - res$level) / (appParams$minStim - appParams$maxStim) * (1 - 1.5 * bglum) + 1.5 * bglum
    ccol <- paste0(gray(ccol), alpha)
    draw.circle(res$x, res$y, radius = res$size / 2, col = ccol, border = NA)
    points(res$x, res$y, pch = 19, cex = cex, col = col)
  }
  text(0, 0, foveadb, col = fovcol, font = 2)
  isna <- is.na(locs$th)
  if(any(isna))  points(locs$x[isna], locs$y[isna], pch = 19, cex = ptcex, col = cols[locs$w[isna]])
  if(any(!isna)) text(locs$x[!isna], locs$y[!isna], locs$th[!isna], col = cols[locs$w[!isna]], font = 2)
}
# template of the plot to show
templatePlotSap <- function(locs, eye, expf = 1.05, lty = 1, lwd = 1,
                            bg = "white", ps = 9, linCol = "lightgray",
                            bsx = 15, bsy = -3, ellipseColor = "gray92",
                            new = FALSE) {
  rad <- 1.5
  par(mar = c(0, 0, 0, 0), bg = bg, ps = ps, new = new)
  if(eye == "L") bsx <- -bsx
  xlim <- c(-30, 30)
  ylim <- c(-30, 30)
  if(!all(is.na(locs$x))) {
    if(min(locs$x, na.rm = TRUE) < xlim[1]) xlim[1] <- min(locs$x, na.rm = TRUE)
    if(max(locs$x, na.rm = TRUE) > xlim[2]) xlim[2] <- max(locs$x, na.rm = TRUE)
  }
  if(!all(is.na(locs$y))) {
    if(min(locs$y, na.rm = TRUE) < ylim[1]) ylim[1] <- min(locs$y, na.rm = TRUE)
    if(max(locs$y, na.rm = TRUE) > ylim[2]) ylim[2] <- max(locs$y, na.rm = TRUE)
  }
  xlim <- 10 * sign(xlim) * ceiling(abs(xlim / 10))
  ylim <- 10 * sign(ylim) * ceiling(abs(ylim / 10))
  r <- max(c(xlim, ylim))
  plot(0, 0, typ = "n", xlim = expf * xlim, ylim = expf * ylim, asp = 1,
       axes = FALSE, ann = FALSE, bty = "n")
  draw.ellipse(bsx, bsy, 2.75, 3.75, col = ellipseColor, border = ellipseColor)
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