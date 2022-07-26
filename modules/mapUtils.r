enableMapRunElements <- function()
  enableElements(c("close", "prior", "map", "target", "tracking", "resolution", "extent", "size", "proj", "nreps", "score", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
disableMapRunElements <- function()
  disableElements(c("close", "prior", "map", "target", "tracking", "resolution", "extent", "size", "proj", "nreps", "score", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
# fill table with circle tests for the patient
fillPriorTestTableMap <- function(patient, prior) {
  if(is.null(patient) || is.na(patient$id)) return(NULL)
  fname <- paste0("results/", patient$id, "_", prior, ".csv")
  if(file.exists(fname)) {
    priorTable <- read.csv(fname, stringsAsFactors = FALSE)
    priorTable <- priorTable[order(priorTable$time, decreasing = TRUE),]
    priorTable <- priorTable[order(priorTable$date, decreasing = TRUE),]
    return(priorTable)
  } else return(NULL)
}
# format prior tests table for output
formatPriorTestTableMap <- function(priorTable) {
  if(!is.null(priorTable))
    table <- priorTable[,c(2, 3, 4, 6)]
  else table <- data.frame(eye = character(0), date = character(0),
                           time = character(0), machine = character(0))
  names(table) <- c("Eye", "Date", "Time", "Machine")
  table <- datatable(table, selection = "single", rownames = FALSE,
                     options = list(pageLength = 5, lengthChange = FALSE))
  table <- formatStyle(table, columns = 0, target = "row", lineHeight = "75%")
  return(table)
}
# get locations from prior test
getPriorTestLocations <- function(subj, prior) {
  fname <- paste0("results/logs/", paste(subj$id, prior, "locs",
                                         gsub("-", "", subj$date),
                                         gsub(":", "", subj$time), sep = "_"), ".csv")
  return(read.csv(fname, stringsAsFactors = FALSE))
}
# gets the scotoma paths from a prior circle test
priorScotomaPaths <- function(subj, locs, score, resolution) {
  locs$x <- locs$x - subj$bscx
  locs$y <- locs$y - subj$bscy
  r <- max(sqrt(locs$x^2 + locs$y^2))
  locs$scotoma <- 0
  tiles <- dirichlet(ppp(locs$x, locs$y, setminus.owin(
    owin(poly = circularHull(r + resolution)), owin(poly = innerHull()))))$tiles
  locidxs <- which(sapply(1:nrow(locs), function(loc) return(isScotoma(loc, locs, tiles))))
  if(length(locidxs) == 0) return(NULL)
  nscotoma <- 0
  for(loc in locidxs) {
    if(locs$scotoma[loc] != 0) next # already assigned to a scotoma
    # if any of its neighbors have already been assigned, then this location and neighbors belong to the same scotoma
    nn <-  neighbors(loc, locs, tiles)
    nn <- nn[nn %in% locidxs] # keep only damaged locations
    if(length(nn) > 0) nnscotoma <- max(locs$scotoma[nn])
    else nnscotoma <- 0
    if(nnscotoma != 0) locs$scotoma[c(loc, nn)] <- nnscotoma
    else { # otherwise it is a new scotoma and all neighbors should be assigned that scotoma number
      nscotoma <- nscotoma + 1
      locs$scotoma[c(loc, nn)] <- nscotoma
    }
  }
  locs <- filterScotomata(scotomata(locs, tiles), score)
  if(sum(locs$scotoma) == 0) return(NULL)
  paths <- lapply(1:max(locs$scotoma), function(scotoma) scotomaPaths(locs, 0, 0, scotoma, resolution))
  paths[sapply(paths, is.null)] <- NULL
  return(list(r = r, paths = paths))
}
# generate the space of test locations
buildSpace <- function(bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax, res) {
  if(rmax <= rmin | xmax <= xmin | ymax <= ymin | res <= 0) return(NULL)
  x <- seq(xmin, xmax, by = res)
  y <- seq(ymax, ymin, by = -res)
  locs <- data.frame(x = rep(x, times = length(y)), y = rep(y, each = length(x)))
  locs$r <- sqrt((locs$x - bscx)^2 + (locs$y - bscy)^2)
  idx <- locs$r >= rmin & locs$r <= rmax
  if(sum(idx) == 0) return(NULL)
  locs$scotoma <- 0
  return(locs[idx,])
}
# compute initial test locations
initialTestLocations <- function(subj, prior, nreps, resolution, extent, score, size, rmin, rmax, xmin, xmax, ymin, ymax) {
  alg <- list(subj = subj, rmin = rmin, rmax = rmax, xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
              nreps = nreps, resolution = resolution, extent = extent, score = score, stage = 1,
              paths = list(mid = NULL, min = NULL, max = NULL),
              locs = NA, tiles = NA, res = data.frame(), r = NA)
  priorPaths <- priorScotomaPaths(subj, getPriorTestLocations(subj, prior), score, resolution)
  alg$r <- priorPaths$r
  alg$paths <- priorPaths$paths
  if(length(alg$paths) == 0) return(NULL)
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
# check if we are done
alldone <- function(alg) {
  return(FALSE)
}
# computes the size of the a scotoma and returns it along with minimum and maximum width
testArea <- function(alg)
  return(sum(sapply(1:max(alg$locs$region), function(region)
    regionArea(alg$locs, alg$resolution, region))))
# computes the size of the a scotoma and returns it along with minimum and maximum width
scotomataArea <- function(alg)
  return(sum(sapply(1:max(alg$locs$region), function(region)
    scotomaArea(alg$locs, alg$resolution, region))))
# send generated circle locations
sendMapLocs <- function(locs) {
  msg <- paste(c(nrow(locs), locs$x, locs$y, locs$size, locs$th), collapse = " ")
  ShinySender$push(title = "locs", message = msg)
}
# send locations to open 
sendNewLocs <- function(idx) {
  msg <- paste(idx, collapse = " ")
  ShinySender$push(title = "indices", message = msg)
}
# parse results of scotoma mapping perimetry
parseMapResults <- function(received, tt, tp) {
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
mapPlot <- function(alg, runParams, space) {
  cexMini <- 0.1
  cexSmall <- 0.25
  cexMedium <- 0.5
  cexBig <- 0.75
  scotomaCol <- "#FF000040"
  eye <- runParams$eye
  if(eye == "R") bscx <- runParams$bs$x
  else bscx <- -runParams$bs$x
  bscy <- runParams$bs$y
  templatePlotMap(eye, bscx, bscy, alg$rmin, alg$rmax, alg$xmin, alg$xmax, alg$ymin, alg$ymax, alg$resolution)
  if(!is.null(alg) && !is.null(alg$locs)) {
    for(region in unique(alg$locs$region[alg$locs$region > 0]))
      plot(shift(alg$paths[[region]]$poly, vec = c(bscx, bscy)), add = TRUE, col = scotomaCol, border = scotomaCol)
    if(space)
      points(alg$locs$x[alg$locs$region == 0], alg$locs$y[alg$locs$region == 0], pch = 19, cex = cexMini, col = "gray")
    locs <- alg$locs[alg$locs$region > 0,]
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
# template of the plot
templatePlotMap <- function(eye, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax, resolution,
                            xlim = c(-30, 30), ylim = c(-30, 30),
                            expf = 1.05, lty = 1, lwd = 1,
                            bg = "white", ps = 9, linCol = "lightgray",
                            ellipseColor = "gray92", new = FALSE) {
  offset <- 0.5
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
  # ellipse
  draw.ellipse(bscx, bscy, 2.75, 3.75, col = ellipseColor, border = ellipseColor)
  # adaptive test limits
  if(!is.null(rmin))
    plot(intersect.owin(setminus.owin(shift(owin(poly = circularHull(rmax + resolution)), c(bscx, bscy)),
                                      shift(owin(poly = innerHull()), c(bscx, bscy))),
                        owin(xrange = c(xmin - offset, xmax + offset),
                             yrange = c(ymin - offset, ymax + offset))), add = TRUE, lty = 3)
}
# get paths from rmin to rmax, with r the distance from the blind spot
getPaths <- function(path, rmin, rmax) {
  res <- 0.01
  r <- seq(0, 100, by = jres)
  xymin <- path$min(r)
  xymid <- path$mid(r)
  xymax <- path$max(r)
  rrmin <- polar(xymin)$r
  rrmid <- polar(xymid)$r
  rrmax <- polar(xymax)$r
  return(list(
    min = xymin[rrmin >= rmin & rrmin <= rmax,],
    mid = xymid[rrmid >= rmin & rrmid <= rmax,],
    max = xymax[rrmax >= rmin & rrmax <= rmax,]
  ))
}
# render results of scotoma mapping perimetry
renderMapResult <- function(trialRes, alg) {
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
prepareToSaveMap <- function(alg, appParams, runParams, tracking, tdate, ttime, comments) {
  dat <- data.frame(id = alg$subj$id, eye = alg$subj$eye, date = tdate, time = ttime, testType = "map",
                    machine = appParams$machine, priorType = alg$subj$testType,
                    priorDate = alg$subj$date, priorTime = alg$subj$time,
                    age = alg$subj$age, gh = alg$subj$gh, dbOffset = alg$subj$dbOffset,
                    type = alg$subj$type, nreps = alg$nreps, rmin = alg$rmin, rmax = alg$rmax,
                    xmin = alg$xmin, xmax = alg$xmax, ymin = alg$ymin, ymax = alg$ymax,
                    score = alg$score, resolution = alg$resolution, extent = alg$extent,
                    presTime = appParams$presTime, respWin = appParams$respWin, tracking = tracking,
                    prlx = runParams$prl$x, prly = runParams$prl$y,
                    onhx = runParams$onh$x, onhy = runParams$onh$y,
                    bscx = alg$subj$bscx, bscy = alg$subj$bscy,
                    npres = NA, respTimeMean = NA, respTimeSd = NA,
                    duration = NA, pause = NA, comments = comments)
  # test and pause time
  dat$duration <- secsToMins(alg$res$tt[length(alg$res$tt)])
  dat$pause <- secsToMins(alg$res$tp[length(alg$res$tp)])
  # compute response time SD and mean
  rt <- alg$res$time[which(alg$res$seen == TRUE)]
  dat$respTimeMean <- round(mean(rt))
  dat$respTimeSd <- round(sd(rt))
  # number of presentations and responses below 150 ms and above 600 ms
  dat$npres <- nrow(alg$res)
  return(dat)
}