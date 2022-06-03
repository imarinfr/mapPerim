# get all available reports and sort them by date, then time
getReports <- function(patientTable) {
  fnames <- dir("results/", pattern = "*.csv")
  if(length(fnames) == 0) return(NULL)
  fnames <- paste("results", fnames, sep = "/")
  reports <- do.call(rbind, lapply(fnames, function(ff) {
    dat <- read.csv(ff, stringsAsFactors = FALSE)
    dat <- dat[,c(1:6)]
    dat$fname <- ff
    return(dat)
  }))
  # merge with patient db table to get name, surname, and type of the patient
  reports <- merge(patientTable[,c("id", "name", "surname")], reports, by = "id")
  reports$date <- as.Date(reports$date)
  # sort by date and time
  reports <- reports[order(reports$time, decreasing = TRUE),]
  reports <- reports[order(reports$date, decreasing = TRUE),]
  return(reports)
}
# get record from results
getResults <- function(dat) {
  record <- read.csv(dat$fname, stringsAsFactors = FALSE)
  record <- record[which(record$date == dat$date[1] & record$time == dat$time[1]),]
  fname <- paste0("results/logs/", paste(dat$id, dat$testType,
                                         gsub("-", "", record$date),
                                         gsub(":", "", record$time), sep = "_"), ".csv")
  res <- read.csv(fname, stringsAsFactors = FALSE)
  fname <- paste0("results/logs/", paste(dat$id, dat$testType, "locs",
                                            gsub("-", "", record$date),
                                            gsub(":", "", record$time), sep = "_"), ".csv")
  locs <- read.csv(fname, stringsAsFactors = FALSE)
  return(list(record = record, res = res, locs = locs))
}
# show plot
showPlot <- function(record, locs, ps = 9, new = FALSE) {
  if(is.null(locs)) return(NULL)
  eye <- record$eye
  bsx <- as.numeric(record$bscx)
  bsy <- as.numeric(record$bscy)
  if(record$testType == "sap") showPlotSap(locs, eye, bsx, bsy, record$foveadb, ps, new)
  if(record$testType == "circle") showPlotCircle(locs, eye, bsx, bsy, record$nreps, ps, new)
}
# plot for static automated perimetry
showPlotSap <- function(locs, eye, bsx, bsy, foveadb, ps, new) {
  templatePlotSap(locs = locs, eye = eye, bsx = bsx, bsy = bsy, ps = ps, new = new)
  alpha <- "AA"
  # unfinished symbols are presented in gray, finished symbols in black
  cols <- brewer.pal(8, "Dark2")[1:max(locs$w, na.rm = TRUE)]
  cols[1] <- "#000000"
  fovcol <- "black"
  text(0, 0, foveadb, col = fovcol, font = 2)
  isna <- is.na(locs$th)
  if(any(isna))  points(locs$x[isna], locs$y[isna], pch = 19, cex = 0.75, col = paste0(cols[locs$w[isna]], alpha))
  if(any(!isna)) text(locs$x[!isna], locs$y[!isna], locs$th[!isna], col = cols[locs$w[!isna]], font = 2)
}
# plot for circle perimetry
showPlotCircle <- function(locs, eye, bsx, bsy, nreps, ps, new) {
  ellipseColor <- "gray92"
  sc <- 0.5
  cexSmall <- sc * 0.5
  cexMedium <- sc * 0.75
  cexBig <- sc * 1.25
  templatePlotCircle(eye, ps = ps, new = new)
  draw.ellipse(bsx, bsy, 2.75, 3.75, col = ellipseColor, border = ellipseColor)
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
# render report
generateReport <- function(record, res, npoints) {
  if(!is.null(record)) {
    if(record$testType == "sap")
      return(generateReportSap(record, res, npoints))
    if(record$testType == "circle")
      return(generateReportCircle(record, res, npoints))
  }
  return(NULL)
}
# show report for static automated perimetry
generateReportSap <- function(record, res, npoints) {
  id <- record$id
  eye <- record$eye
  date <- record$date
  time <- record$time
  age <- record$age
  type <- record$type
  machine <- record$machine
  algorithm <- record$algorithm
  stopType <- record$stopType
  stopValue <- record$stopValue
  npres <- sum(res$type == "N")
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
  if(rtm != "") rtm <- paste(rtm, "ms")
  if(rtsd != "") rtsd <- paste(rtsd, "ms")
  # patient info
  txt <- paste("<strong>Patient ID:</strong>", id, "<br/>")
  txt <- paste(txt, "<strong>Eye:</strong>", eye, "<br/>")
  txt <- paste(txt, "<strong>Date:</strong>", date, "<br/>")
  txt <- paste(txt, "<strong>Time:</strong>", time, "<br/>")
  txt <- paste(txt, "<strong>Patient Age:</strong>", age, "<br/>")
  txt <- paste(txt, "<strong>Patient Type:</strong>", type, "<br/><br/>")
  # test info
  txt <- paste(txt, "<strong>Device:</strong>", machine, "<br/>")
  txt <- paste(txt, "<strong>Algorithm:</strong>", algorithm, "<br/>")
  if(algorithm == "Staircase")
    txt <- paste(txt, "<strong>TODO</strong><br/>")
  else if(algorithm == "Full Threshold")
    txt <- paste(txt, "<strong>TODO</strong><br/>")
  else if(algorithm == "ZEST") {
    if(stopType == "N")
      txt <- paste(txt, "<strong>Stop Type:</strong> Num Pres.<br/>")
    if(stopType == "S")
      txt <- paste(txt, "<strong>Stop Type:</strong> Standard Dev.<br/>")
    if(stopType == "H")
      txt <- paste(txt, "<strong>Stop Type:</strong> Entropy<br/>")
    txt <- paste(txt, "<strong>Stop Value:</strong>", stopValue, "dB<br/>")
  }
  txt <- paste0(txt, "<br/>")
  # False positives and negatives
  txt <- paste(txt, "<strong>False Positives:</strong>", fp, "of", fpt)
  txt <- paste0(txt, " (", fpp, "%)<br/>")
  txt <- paste(txt, "<strong>False Negatives:</strong>", fn, "of", fnt)
  txt <- paste0(txt, " (", fnp, "%)<br/><br/>")
  txt <- paste(txt, "<strong>Mean Response Time:</strong>", rtm, "<br/>")
  txt <- paste(txt, "<strong>SD of Response Time:</strong>", rtsd, "<br/><br/>")
  # Progress, test time and pause time
  txt <- paste(txt, "<strong>Presentations:</strong>", npres, "<br/>")
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  txt <- paste0(txt, "<br/>")
  return(txt)
}
# render report
generateReportCircle <- function(record, res, npoints) {
  id <- record$id
  eye <- record$eye
  date <- record$date
  time <- record$time
  age <- as.numeric(record$age)
  type <- record$type
  machine <- record$machine
  nreps <- as.numeric(record$nreps)
  ddb <- as.numeric(record$dbOffset)
  gh <- as.numeric(record$gh)
  npres <- nreps * npoints
  # compute response time SD and mean
  rt <- res$time[which(res$type == "N" & res$seen == TRUE)]
  if(length(rt) > 1) { # can only calculate SD if there are more than 2 response times available
    rtm  <- round(mean(rt))
    rtsd <- round(sd(rt))
  } else rtsd <- rtm <- ""
  # calculate test time and pause time
  tttxt <- secsToMins(res$tt[length(res$tt)])  
  tptxt <- secsToMins(res$tp[length(res$tp)])
  if(rtm != "") rtm <- paste(rtm, "ms")
  if(rtsd != "") rtsd <- paste(rtsd, "ms")
  # patient info
  txt <- paste("<strong>Patient ID:</strong>", id, "<br/>")
  txt <- paste(txt, "<strong>Eye:</strong>", eye, "<br/>")
  txt <- paste(txt, "<strong>Date:</strong>", date, "<br/>")
  txt <- paste(txt, "<strong>Time:</strong>", time, "<br/>")
  txt <- paste(txt, "<strong>Patient Age:</strong>", age, "<br/>")
  txt <- paste(txt, "<strong>Patient Type:</strong>", type, "<br/><br/>")
  # test info
  txt <- paste(txt, "<strong>Device:</strong>", machine, "<br/>")
  txt <- paste(txt, "<strong>Circle Perimetry:</strong><br/>")
  txt <- paste(txt, "<strong>Suprathr level:</strong>", ddb, " dB<br/>")
  txt <- paste(txt, "<strong>General height:</strong>", gh, " dB<br/>")
  txt <- paste(txt, "<strong>Repetitions:</strong>", nreps, "<br/>")
  txt <- paste0(txt, "<br/>")
  # Progress, test time and pause time
  txt <- paste(txt, "<strong>Presentations:</strong>", npres, "<br/>")
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  txt <- paste0(txt, "<br/>")
  return(txt)
}
# parse text
parsetxt <- function(txt) {
  txt <- strsplit(strsplit(txt, split = "<br/><br/>")[[1]], "<br/>")
  txt <- lapply(txt, function(tt) {
    tt <- gsub("<strong>", "", tt, )
    tt <- strsplit(tt, "</strong>")
  })
  nblocks <- length(txt)
  nrows <- rep(NA, nblocks)
  for(i in 1:nblocks) {
    nrows[i] <- length(txt[[i]])
    txt[[i]] <- do.call(rbind, lapply(txt[[i]], function(tt) data.frame(title = trimws(tt[1]), txt = trimws(tt[2]))))
  }
  return(list(nblocks = nblocks, nrows = nrows, dat = txt))
}
# mount layout for report
mountlayout <- function() {
  # all the boxes are defined in mm divided by the width and height
  # of the page, also in mm
  boxPlot <- c(0.0125, 0.6625, 0.025, 0.975)
  boxInfo <- c(0.6625, 0.9875, 0.025, 0.975)
  scr <- split.screen(rbind(boxInfo, boxPlot))
  return(list(info = scr[1], plot = scr[2]))
}
# generate pdf report
savePDF <- function(fname, record, locs, res) {
  if(record$testType == "sap") savePDFSap(fname, record, locs, res)
  if(record$testType == "circle") savePDFCircle(fname, record, locs, res)
}
# PDF report for static automated perimetry
savePDFSap <- function(fname, record, locs, res) {
  # width and height in inches
  width  <- 6
  height <- 2.5
  eye <- record$eye
  bsx <- as.numeric(record$bscx)
  bsy <- as.numeric(record$bscy)
  foveadb <- record$foveadb
  pdf(file = fname, width = width, height = height)
  scrlist <- mountlayout()
  # plot
  screen(scrlist$plot)
  showPlotSap(locs, eye, bsx, bsy, foveadb, ps = 6, new = TRUE)
  # info
  screen(scrlist$info)
  dat <- parsetxt(generateReport(record, res, nrow(locs)))
  nblocks <- dat$nblocks
  nrows <- dat$nrows
  dat <- dat$dat
  top <- 1
  lineSep <- top / (sum(nrows) + (nblocks - 1))
  for(i in 1:nblocks) {
    txt <- dat[[i]]
    for(j in 1:nrows[i]) {
      text(0, top, txt[j,1], adj = c(0, 1), font = 2)
      text(1, top, txt[j,2], adj = c(1, 1))
      top <- top - lineSep
    }
    top <- top - lineSep
  }
  close.screen(all.screens = TRUE)
  invisible(dev.off())
}
# PDF report for circle perimetry
savePDFCircle <- function(fname, record, locs, res) {
  # width and height in inches
  width  <- 6
  height <- 2.5
  eye <- record$eye
  bsx <- as.numeric(record$bscx)
  bsy <- as.numeric(record$bscy)
  pdf(file = fname, width = width, height = height)
  scrlist <- mountlayout()
  # plot
  screen(scrlist$plot)
  showPlotCircle(locs, eye, bsx, bsy, ps = 6, new = TRUE)
  # info
  screen(scrlist$info)
  dat <- parsetxt(generateReportCircle(record, res, nrow(locs)))
  nblocks <- dat$nblocks
  nrows <- dat$nrows
  dat <- dat$dat
  top <- 1
  lineSep <- top / (sum(nrows) + (nblocks - 1))
  for(i in 1:nblocks) {
    txt <- dat[[i]]
    for(j in 1:nrows[i]) {
      text(0, top, txt[j,1], adj = c(0, 1), font = 2)
      text(1, top, txt[j,2], adj = c(1, 1))
      top <- top - lineSep
    }
    top <- top - lineSep
  }
  close.screen(all.screens = TRUE)
  invisible(dev.off())
}