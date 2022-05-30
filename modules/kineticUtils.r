enableKineticRunElements <- function()
  enableElements(c("close", "kinetic", "target", "tracking", "par1", "par2", "par3"))
disableKineticRunElements <- function()
  disableElements(c("close", "kinetic", "target", "tracking", "par1", "par2", "par3"))
# fill table with circle tests for the patient
fillPriorTestTableKinetic <- function(patient) {
  if(is.null(patient) || is.na(patient$id)) return(NULL)
  fname <- paste0("results/", patient$id, "_map.csv")
  if(file.exists(fname)) {
    priorTable <- read.csv(fname, stringsAsFactors = FALSE)
    priorTable <- priorTable[order(priorTable$time, decreasing = TRUE),]
    priorTable <- priorTable[order(priorTable$date, decreasing = TRUE),]
    return(priorTable)
  } else return(NULL)
}
# format prior tests table for output
formatPriorTestTableKinetic <- function(priorTable) {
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
getPriorTestLocationsKinetic <- function(priorTest) {
  fname <- paste0("results/logs/", paste(priorTest$id, "map", "locs",
                  gsub("-", "", priorTest$date),
                  gsub(":", "", priorTest$time), sep = "_"), ".csv")
  locs <- read.csv(fname, stringsAsFactors = FALSE)
  return(locs[locs$level < 1,])
}
# parse results of scotoma kinetic perimetry
parseKineticResults <- function(received, tt, tp) {
  
}
# show results of scotoma kinetic perimetry
kineticPlot <- function(locs, runParams) {
  ellipseColor <- "gray92"
  sc <- 0.5
  cexSmall <- sc * 0.5
  cexMedium <- sc * 0.75
  cexBig <- sc * 1.25
  eye <- runParams$eye
  bsx <- runParams$bs$x
  bsy <- runParams$bs$y
  templatePlotKinetic(eye)
  draw.ellipse(bsx, bsy, 2.75, 3.75, col = ellipseColor, border = ellipseColor)
  if(!is.null(locs)) {
    if(eye == "L") locs$x <- -locs$x
    seen <- locs$level == 1
    notSeen <- locs$level < 1
    if(any(seen)) points(locs$x[seen], locs$y[seen], pch = 19, cex = cexSmall, col = "gray25")
    if(any(notSeen)) {
      locs <- locs[notSeen,]
      cols <- rep("#FDAE61", nrow(locs))
      cols[locs$level == 0] <- "#A50026"
      points(locs$x, locs$y, pch = 19, cex = cexBig,  col = cols)
    }
  }
}
# template of the plot
templatePlotKinetic <- function(eye, xlim = c(-30, 30), ylim = c(-30, 30),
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
# render results of scotoma kinetic perimetry
renderKineticResult <- function(trialRes, res, npoints) {
  if(is.null(npoints)) npoints <- 0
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
  if(is.null(res)) {
    rtsd <- rtm <- ""
    nfinished <- npres <- nseen <- fp <- fpt <- fpp <- fn <- fnt <- fnp <- 0
    tttxt <- tptxt <- "00:00"
  } else {
    npres <- length(res$seen)
    nfinished <- sum(res$done)
    nseen <- sum(res$level > 0)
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
  # Response Times
  txt <- paste(txt, "<strong>Mean Response Time:</strong>", rtm, "<br/>")
  txt <- paste(txt, "<strong>SD of Response Time:</strong>", rtsd, "<br/><br/>")
  # Progress
  txt <- paste(txt, "<strong>Seen:</strong>", nseen, "<br/>")
  txt <- paste(txt, "<strong>Presentations:</strong>", npres, "<br/>")
  txt <- paste(txt, "<strong>Finished:</strong>", nfinished, "of", npoints)
  txt <- paste0(txt, " (", ifelse(npoints == 0, 0, round(100 * nfinished / npoints)), "%)<br/><br/>")
  # test time and pause time
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  txt <- paste0(txt, "<br/>")
  return(HTML(txt))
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