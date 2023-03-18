enableEnfaceRunElements <- function()
  enableElements(c("close", "prior", "enface", "target", "tracking", "size", "resolution", "extent", "nreps", "refPoints", "refOffset", "refRelPos", "ddb", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax", "dir"))
disableEnfaceRunElements <- function()
  disableElements(c("close", "prior", "enface", "target", "tracking", "size", "resolution", "extent", "nreps", "refPoints", "refOffset", "refRelPos", "ddb", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax", "dir"))

# Initialize enface algorithm
initAlgorithmEnface <- function(runParams, age, fname, nreps, refRelPos, refOffset, refPoints, ddb, resolution, extent, size, rmin, rmax, xmin, xmax, ymin, ymax) {
  alg <- list(fname = fname, rmin = rmin, rmax = rmax, xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
              nreps = nreps, refcx = NA, refOffset = refOffset, refPoints = refPoints, initialDdb = ddb, resolution = resolution,
              extent = extent, fname = fname, enfaceEye = NA, enfaceLocs = NA, enfacePoly = NA, stage = TYPE[2],
              paths = list(mid = NULL, min = NULL, max = NULL), ddb = ddb, locs = NA, res = data.frame())
  eye <- runParams$eye
  bscx <- runParams$bs$x
  bscy <- runParams$bs$y
  r <- refRelPos * jpolar(data.frame(x = 0, y = 0), bscx, bscy)$r + (1 - refRelPos) * rmin
  alg$refcx <- jcart2cart(cart(data.frame(r = r, phi = 180)), bscx, bscy)$x
  if(alg$refcx < ENFLEN / 2) alg$refcx <- ENFLEN / 2
  if(alg$refcx > bscx - rmin - ENFLEN / 2) alg$refcx <- bscx - rmin - ENFLEN / 2
  dat <- loadEnfaceLocs(fname)
  alg$enfaceEye <- ifelse(dat$eye == "OD", "R", "L")
  alg$enfaceLocs <- dat$locs
  alg$paths <- enfaceLocsPaths(alg$enfaceLocs, bscx, bscy, rmax)
  alg$enfacePoly <- lapply(1:length(alg$paths), function(scotoma) {
    locs <- alg$enfaceLocs[alg$enfaceLocs$scotoma == scotoma,]
    return(owin(poly = locs[convexHull(locs, bscx, bscy),]))
  })
  if(length(alg$paths) == 0) return(NULL)
  if(rmax <= rmin | xmax <= xmin | ymax <= ymin | resolution <= 0) return(NULL)
  alg$locs <- enfaceTestLocs(bscx, bscy, alg$enfaceLocs, alg$paths,
                             alg$refcx, alg$refOffset, alg$refPoints,
                             alg$resolution, alg$extent)
  alg$locs <- alg$locs[alg$locs$x^2 + alg$locs$y^2 <= rmax^2,]
  alg$locs <- alg$locs[(alg$locs$x - bscx)^2 + (alg$locs$y - bscy)^2 > rmin^2,]
  alg$locs <- alg$locs[alg$locs$x >= xmin & alg$locs$x <= xmax & alg$locs$y >= ymin & alg$locs$y <= ymax,]
  alg$locs$stage <- alg$stage
  alg$locs$stage[alg$locs$segment %in% unique(alg$locs$segment[alg$locs$type == TYPE[3]])] <- TYPE[3]
  if(is.null(alg$locs)) return(NULL)
  if(sum(alg$locs$region) == 0) return(NULL)
  alg$locs$size <- size
  alg$locs$th <- round(getMeanNormalSensitivity(alg$locs, age) - ddb, 1)
  alg$locs$level <- 1
  alg$locs$seen <- NA
  alg$locs$done <- FALSE
  return(alg)
}
# load enface file and convert from retinal locations to visual field locations if necessary
loadEnfaceLocs <- function(fname) {
  txt <- scan(fname, what = "character", sep = "\n", quiet = TRUE)
  locs <- parseTextTable(txt[4:length(txt)])
  names(locs) <- c("x", "y", "scotoma")
  if(substr(txt[2], 14, nchar(txt[2])) == "retina") locs$y <- -locs$y
  if(substr(txt[1], 6, 7) == "OS") locs$x <- -locs$x
  locs <- locs[order(locs$x),]
  locs <- locs[order(locs$y, decreasing = TRUE),]
  return(list(eye = substr(txt[1], 6, 7), locs = locs))
}
# Returns the Jansonius paths estimated from the enface locations
enfaceLocsPaths <- function(locs, bscx, bscy, rmax) {
  points <- ppp(locs$x, locs$y,
                setminus.owin(owin(poly = circularHull(0, 0, rmax + OFFSET)),
                              owin(poly = innerHull(bscx, bscy))))
  if(max(locs$scotoma) == 0) return(NULL)
  paths <- lapply(1:max(locs$scotoma), function(scotoma)
    return(scotomaPaths(locs, bscx, bscy, scotoma)))
  return(paths[!sapply(paths, is.null)])
}
# check if all locations are done
allDoneEnface <- function(locs)
  return(all(locs$done))
# send locations to server
sendLocsEnface <- function(locs) {
  msg <- paste(c(nrow(locs), locs$x, locs$y, locs$size, locs$th), collapse = " ")
  ShinySender$push(title = "locs", message = msg)
}
# send locations to open 
sendNewLocsEnface <- function(idx) {
  msg <- paste(idx, collapse = " ")
  ShinySender$push(title = "indices", message = msg)
}
# parse results of scotoma enface perimetry
parseResultsEnface <- function(received, tt, tp) {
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
# show results of scotoma enface perimetry
plotEnface <- function(alg, runParams, rmin, rmax, xmin, xmax, ymin, ymax) {
  cexSmall <- 0.2
  cexMedium <- 1
  cexBig <- 1.25
  scotomaCol <- "#FF000040"
  eye <- runParams$eye
  bscx <- runParams$bs$x
  bscy <- runParams$bs$y
  templatePlot(eye, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax)
  jxaxis <- rbind(data.frame(x = c(bscx, RMAX), y = c(bscy, bscy)),
                  pathMaker(list(phi0 = 180, sl = 0, rmax = RMAX), bscx, bscy)(seq(0, RMAX, by = RES)))
  jxaxis <- jxaxis[jxaxis$x >= xmin & jxaxis$x <= xmax & jxaxis$x >= -rmax & jxaxis$x <= rmax,]
  if(eye == "L") jxaxis$x <- -jxaxis$x
  lines(jxaxis, lwd = 2, col = "black")
  if(!is.null(alg) && !is.null(alg$locs)) {
    for(region in unique(alg$locs$region)) {
      enfacePoly <- alg$enfacePoly[[region]]
      midpath <- alg$paths[[region]]$mid(seq(RMIN, RMAX, by = RES))
      if(eye == "L") {
        enfacePoly <- affine(enfacePoly, mat = diag(c(-1, 1)))
        midpath$x <- -midpath$x
      }
      plot(enfacePoly, add = TRUE, col = scotomaCol, border = scotomaCol)
      lines(midpath$x, midpath$y, lwd = 5, col = "gray90")
    }
    enfaceLocs <- alg$enfaceLocs
    locs <- alg$locs
    if(eye == "L") {
      enfaceLocs$x <- -enfaceLocs$x
      locs$x <- -locs$x
    }
    isna <- is.na(locs$seen)
    seen <- !isna & !is.na(locs$level) & locs$level == 1
    notSeen <- !isna & !is.na(locs$level) & locs$level < 1
    if(any(isna)) points(locs$x[isna], locs$y[isna], pch = 19, cex = cexSmall, col = "gray50")
    if(any(seen)) points(locs$x[seen], locs$y[seen], pch = 19, cex = cexSmall, col = "gray15")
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
# render results of scotoma enface perimetry
renderResultsEnface <- function(trialRes, alg) {
  if(is.null(trialRes)) {
    seentxt <- level <- x <- y <- time <- ""
  } else {
    x <- trialRes$x
    y <- trialRes$y
    level <- trialRes$th
    time <- trialRes$time
    seen <- trialRes$seen
    seentxt <- paste("Stimulus")
    if(seen) {
      seentxt <- paste(seentxt, "<strong>seen</strong>", "in", time, "ms")
    } else
      seentxt <- paste(seentxt, "<strong>not seen</strong>")
  }
  if(is.null(alg$locs)) {
    npoints <- scotomata <- width <- 0
  } else {
    npoints <- sum(alg$locs$stage > 0)
    scotomata <- length(unique(alg$locs$region[alg$locs$region > 0]))
  }
  if(is.null(alg) || nrow(alg$res) == 0) {
    stage <- rtsd <- rtm <- ""
    nfinished <- npres <- nseen <- fp <- fpt <- fpp <- fn <- fnt <- fnp <- 0
    tttxt <- tptxt <- "00:00"
  } else {
    stage <- ifelse(alg$stage == TYPE[2], "OCT", "Nasal")
    npres <- length(alg$res$seen)
    nfinished <- sum(alg$locs$done)
    nseen <- sum(alg$res$level > 0)
    # compute response time SD and mean
    rt <- alg$res$time[alg$res$seen == TRUE]
    if(length(rt) > 1) { # can only calculate SD if there are more than 2 response times available
      rtm  <- round(mean(rt))
      rtsd <- round(sd(rt))
    } else rtsd <- rtm <- ""
    # calculate test time and pause time
    tttxt <- secsToMins(alg$res$tt[length(alg$res$tt)])  
    tptxt <- secsToMins(alg$res$tp[length(alg$res$tp)])
  }
  if(x != "") x <- paste(x, "degrees")
  if(y != "") y <- paste(y, "degrees")
  if(level != "") level <- paste(level, "dB")
  if(rtm != "") rtm <- paste(rtm, "ms")
  if(rtsd != "") rtsd <- paste(rtsd, "ms")
  # get state text
  txt <- paste("<strong>Stage:</strong>", stage, "<br/>")
  txt <- paste(txt, "<strong>Stimulus x:</strong>", x, "<br/>")
  txt <- paste(txt, "<strong>Stimulus y:</strong>", y, "<br/>")
  txt <- paste(txt, "<strong>Level:</strong>", level, "<br/><br/>")
  txt <- paste0(txt, seentxt, "<br/><br/>")
  # brief scotoma stats
  txt <- paste0(txt, "<strong>Number of Scotomata:</strong> ", scotomata, "<br/>")
  # Progress
  txt <- paste(txt, "<strong>Seen:</strong>", nseen, "<br/>")
  txt <- paste(txt, "<strong>Presentations:</strong>", npres, "<br/>")
  txt <- paste(txt, "<strong>Finished:</strong>", nfinished, "of", npoints)
  txt <- paste0(txt, " (", ifelse(npoints == 0, 0, round(100 * nfinished / npoints)), "%)<br/>")
  # Response Times
  txt <- paste(txt, "<strong>Mean Response Time:</strong>", rtm, "<br/>")
  txt <- paste(txt, "<strong>SD of Response Time:</strong>", rtsd, "<br/>")
  # test time and pause time
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  return(HTML(txt))
}
# prepare results to save
prepareToSaveEnface <- function(patient, alg, appParams, runParams, tracking, tdate, ttime, comments) {
  dat <- data.frame(id = patient$id, eye = runParams$eye, date = tdate, time = ttime, testType = "enface",
                    machine = appParams$machine, age = patient$age, type = patient$type,
                    nregions = NA, nreps = alg$nreps, refcx = alg$refcx, refOffset =  alg$refOffset, 
                    initialDdb = alg$initialDdb, ddb = alg$ddb, resolution = alg$resolution,
                    extent = alg$extent, enfaceEye = alg$enfaceEye, rmin = alg$rmin, rmax = alg$rmax,
                    xmin = alg$xmin, xmax = alg$xmax, ymin = alg$ymin, ymax = alg$ymax,
                    presTime = appParams$presTime, respWin = appParams$respWin,
                    tracking = tracking, prlx = runParams$prl$x, prly = runParams$prl$y,
                    onhx = runParams$onh$x, onhy = runParams$onh$y,
                    bscx = runParams$bs$x, bscy = runParams$bs$y, npres = NA, 
                    respTimeMean = NA, respTimeSd = NA, duration = NA, pause = NA,
                    comments = comments, fnameEnface = alg$fname)
  # test and pause time
  dat$duration <- secsToMins(alg$res$tt[length(alg$res$tt)])
  dat$pause <- secsToMins(alg$res$tp[length(alg$res$tp)])
  # compute response time SD and mean
  rt <- alg$res$time[which(alg$res$seen == TRUE)]
  dat$respTimeMean <- round(mean(rt))
  dat$respTimeSd <- round(sd(rt))
  # number of stages, regions, scotomata, and presentations
  dat$nregions <- length(unique(alg$locs$region))
  dat$npres <- nrow(alg$res)
  return(dat)
}