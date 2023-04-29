enableMapRunElements <- function()
  enableElements(c("close", "prior", "map", "target", "tracking", "score", "size", "resolution", "extent", "nreps", "proj", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
disableMapRunElements <- function()
  disableElements(c("close", "prior", "map", "target", "tracking", "score", "size", "resolution", "extent", "nreps", "proj", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
# Initialize adaptive mapping algorithm
initAlgorithmMap <- function(subj, prior, nreps, resolution, extent, score, size, rmin, rmax, xmin, xmax, ymin, ymax) {
  alg <- list(subj = subj, rmin = rmin, rmax = rmax, xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
              nreps = nreps, resolution = resolution, extent = extent, score = score, stage = 1,
              paths = list(mid = NULL, min = NULL, max = NULL),
              locs = NA, tiles = NA, res = data.frame(), r = NA)
  priorPaths <- priorScotomaPaths(subj, getPriorTestLocations(subj, prior), score)
  alg$r <- priorPaths$r
  alg$paths <- priorPaths$paths
  if(length(alg$paths) == 0) return(NULL)
  if(subj$eye == "L") {
    xmin2 <- xmin
    xmin <- -xmax
    xmax <- -xmin2
  }
  alg$locs <- buildSpace(subj$bscx, subj$bscy, rmin, rmax, xmin, xmax, ymin, ymax, resolution)
  if(is.null(alg$locs)) return(NULL)
  alg$tiles <- lapply(1:nrow(alg$locs), function(i)
    owin(xrange = alg$locs$x[i] + resolution / 2 * c(-1, 1), yrange = alg$locs$y[i] + resolution / 2 * c(-1, 1)))
  alg$locs$region <- locsRegions(alg$locs, alg$paths, subj$bscx, subj$bscy, resolution, extent, alg$r)
  if(sum(alg$locs$region) == 0) return(NULL)
  alg$locs$stage <- 0
  alg$locs$stage[alg$locs$region > 0] <- alg$stage
  alg$locs$size <- size
  ddb <- subj$gh - subj$dbOffset
  alg$locs$th <- round(getMeanNormalSensitivity(alg$locs, subj$age) + ddb, 1)
  alg$locs$level <- 1
  alg$locs$seen <- NA
  alg$locs$done <- FALSE
  return(alg)
}
# check if all locations are done
allDoneMap <- function(locs)
  return(all(locs$done[locs$region > 0]))
# computes the size of the a scotoma and returns it along with minimum and maximum width
testArea <- function(alg)
  return(sum(sapply(1:max(alg$locs$region), function(region)
    regionArea(alg$locs, alg$resolution, region))))
# computes the size of the a scotoma and returns it along with minimum and maximum width
scotomataArea <- function(alg)
  return(sum(sapply(1:max(alg$locs$scotoma), function(scotoma)
    scotomaArea(alg$locs, alg$resolution, scotoma))))
# send locations to server
sendLocsMap <- function(locs) {
  msg <- paste(c(nrow(locs), locs$x, locs$y, locs$size, locs$th), collapse = " ")
  ShinySender$push(title = "locs", message = msg)
}
# send locations to open 
sendNewLocsMap <- function(idx) {
  msg <- paste(idx, collapse = " ")
  ShinySender$push(title = "indices", message = msg)
}
# parse results of scotoma mapping perimetry
parseResultsMap <- function(received, tt, tp) {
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
# show results of scotoma mapping perimetry
plotMap <- function(alg, runParams, space, rmin, rmax, xmin, xmax, ymin, ymax) {
  cexMini <- 0.1
  cexSmall <- 0.2
  cexMedium <- 0.3
  cexBig <- 0.5
  scotomaCol <- "#FF000040"
  eye <- runParams$eye
  bscx <- runParams$bs$x
  bscy <- runParams$bs$y
  if(is.na(xmin) || is.na(xmax) || is.na(ymin) || is.na(ymax) || xmin > xmax || ymin > ymax)
    return(NULL)
  templatePlot(eye, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax)
  if(!is.null(alg) && !is.null(alg$locs)) {
    for(region in unique(alg$locs$region[alg$locs$region > 0])) {
      poly <- alg$paths[[region]]$poly
      if(eye == "L") poly <- affine(poly, mat = diag(c(-1, 1)))
      plot(poly, add = TRUE, col = scotomaCol, border = scotomaCol)
    }
    locs <- alg$locs
    if(eye == "L") locs$x <- -locs$x
    if(space)
      points(locs$x[locs$region == 0], locs$y[locs$region == 0], pch = 19, cex = cexMini, col = "gray")
    locs <- locs[locs$region > 0,]
    isna <- is.na(locs$seen)
    seen <- !isna & !is.na(locs$level) & locs$level == 1
    notSeen <- !isna & !is.na(locs$level) & locs$level < 1
    if(any(isna)) points(locs$x[isna], locs$y[isna], pch = 19, cex = cexSmall, col = "gray75")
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
# render results of scotoma mapping perimetry
renderResultsMap <- function(trialRes, alg) {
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
    npoints <- scotomata <- sperc <- tarea <- width <- 0
  } else {
    npoints <- sum(alg$locs$stage > 0)
    scotomata <- length(unique(alg$locs$region[alg$locs$region > 0]))
    tarea <- round(testArea(alg))
    sperc <- round(100 * scotomataArea(alg) / testArea(alg))
  }
  if(is.null(alg) || nrow(alg$res) == 0) {
    rtsd <- rtm <- ""
    stage <- nfinished <- npres <- nseen <- fp <- fpt <- fpp <- fn <- fnt <- fnp <- 0
    tttxt <- tptxt <- "00:00"
  } else {
    stage <- alg$stage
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
  txt <- paste0(txt, "<strong>Test Area:</strong> ", tarea, "\u00B0\u00B2<br/>")
  txt <- paste0(txt, "<strong>Percentage Damaged:</strong> ", sperc, "%<br/>")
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
prepareToSaveMap <- function(alg, locs, appParams, runParams, tracking, tdate, ttime, comments) {
  dat <- data.frame(id = alg$subj$id, eye = alg$subj$eye, date = tdate, time = ttime, testType = "map",
                    machine = appParams$machine, priorType = alg$subj$testType,
                    priorDate = alg$subj$date, priorTime = alg$subj$time,
                    age = alg$subj$age, gh = alg$subj$gh, dbOffset = alg$subj$dbOffset,
                    type = alg$subj$type, nstages = NA, nregions = NA, nscotomata = NA,
                    nreps = alg$nreps, rmin = alg$rmin, rmax = alg$rmax,
                    xmin = alg$xmin, xmax = alg$xmax, ymin = alg$ymin, ymax = alg$ymax,
                    score = alg$score, resolution = alg$resolution, extent = alg$extent,
                    presTime = appParams$presTime, respWin = appParams$respWin,
                    tracking = tracking, prlx = runParams$prl$x, prly = runParams$prl$y,
                    onhx = runParams$onh$x, onhy = runParams$onh$y,
                    bscx = alg$subj$bscx, bscy = alg$subj$bscy, npres = NA, 
                    respTimeMean = NA, respTimeSd = NA, duration = NA, pause = NA,
                    comments = comments)
  # test and pause time
  dat$duration <- secsToMins(alg$res$tt[length(alg$res$tt)])
  dat$pause <- secsToMins(alg$res$tp[length(alg$res$tp)])
  # compute response time SD and mean
  rt <- alg$res$time[which(alg$res$seen == TRUE)]
  dat$respTimeMean <- round(mean(rt))
  dat$respTimeSd <- round(sd(rt))
  # number of stages, regions, scotomata, and presentations
  dat$nstages <- alg$stage
  dat$nregions <- length(unique(locs$region))
  dat$nscotomata <- length(unique(locs$scotoma))
  dat$npres <- nrow(alg$res)
  return(dat)
}