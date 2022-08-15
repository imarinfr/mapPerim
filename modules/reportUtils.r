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
# fill report table
selectReports <- function(reports, type)
  return(reports[reports$testType == type,])
# format prior tests table for output
formatReportTable <- function(reportTable) {
  if(!is.null(reportTable)) table <- reportTable[,c("id", "name", "surname", "eye", "date", "time", "machine")]
  else table <- data.frame(id = character(0), name = character(0), surname = character(0),
                           eye = character(0), date = character(0), time = character(0),
                           machine = character(0))
  names(table) <- c("ID", "Name", "Surname", "Eye", "Date", "Time", "Machine")
  table <- datatable(table, selection = "single", rownames = FALSE,
                     options = list(pageLength = 5, lengthChange = FALSE))
  table <- formatStyle(table, columns = 0, target = "row", lineHeight = "75%")
  return(table)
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
# for map perimetry, obtain the scotomata
processScotomata <- function(record, locs) {
  r <- max(sqrt((locs$x - record$bscx)^2 + (locs$y - record$bscy)^2))
  locs$scotoma <- 0
  tiles <- dirichlet(ppp(locs$x, locs$y, setminus.owin(
    owin(poly = circularHull(record$bscx, record$bscy, r + OFFSET)),
    owin(poly = innerHull(record$bscx, record$bscy)))))$tiles
  return(filterScotomata(scotomata(locs, record$bscx, record$bscy, tiles), record$score))
}
# show plot
showPlot <- function(record, locs, cs = 1, ps = 9, new = FALSE) {
  if(is.null(locs)) return(NULL)
  if(record$testType == "map")
    showModal(modalDialog(title = "Report generation", "Doing the other thing", footer = NULL))
  eye <- record$eye
  bscx <- as.numeric(record$bscx)
  bscy <- as.numeric(record$bscy)
  if(record$testType == "sap") showPlotSap(record, locs, ps, new)
  if(record$testType == "circle") showPlotCircle(record, locs, cs, ps, new)
  if(record$testType == "map") showPlotMap(record, locs, cs, ps, new)
  if(record$testType == "depth") showPlotDepth(record, locs, cs, ps, new)
  if(record$testType == "kinetic") showPlotKinetic(record, locs, cs, ps, new)
  if(record$testType == "map") removeModal()
}
# plot for static automated perimetry
showPlotSap <- function(record, locs, ps, new) {
  alpha <- "AA"
  templatePlotSap(locs = locs, eye = record$eye, bscx = record$bscx, bscy = record$bscy, ps = ps, new = new)
  if(record$eye == "L") locs$x <- -locs$x
  # unfinished symbols are presented in gray, finished symbols in black
  cols <- brewer.pal(8, "Dark2")[1:max(locs$w, na.rm = TRUE)]
  cols[1] <- "#000000"
  fovcol <- "black"
  text(0, 0, record$foveadb, col = fovcol, font = 2)
  isna <- is.na(locs$th)
  if(any(isna))  points(locs$x[isna], locs$y[isna], pch = 19, cex = 0.75, col = paste0(cols[locs$w[isna]], alpha))
  if(any(!isna)) text(locs$x[!isna], locs$y[!isna], locs$th[!isna], col = cols[locs$w[!isna]], font = 2)
}
# plot for circle perimetry
showPlotCircle <- function(record, locs, sc, ps, new) {
  offset <- sc * 1.0
  cexSmall <- sc * 0.5
  cexBig <- sc * 1.5
  templatePlotCircle(eye = record$eye, bscx = record$bscx, bscy = record$bscy, ps = ps, new = new)
  if(record$eye == "L") locs$x <- -locs$x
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
# plot for map perimetry
showPlotMap <- function(record, locs, sc, ps, new) {
  offset <- sc * 0.5
  cexSmall <- sc * 0.05
  cexBig <- sc * 0.25
  scotomaCol <- "#FF000040"
  templatePlot(record$eye, record$bscx, record$bscy, record$rmin,
               record$rmax, record$xmin, record$xmax, record$ymin, record$ymax,
               ltyBdry = 2, ps = ps, new = new)
  idxscotoma <- unique(locs$scotoma[locs$scotoma > 0])
  paths <- lapply(idxscotoma, function(scotoma)
    scotomaPaths(locs, record$bscx, record$bscy, scotoma, record$resolution))
  if(length(idxscotoma) > 0) for(scotoma in 1:length(idxscotoma)) {
    poly <- paths[[scotoma]]$poly
    if(record$eye == "L") poly <- affine(poly, mat = diag(c(-1, 1)))
    plot(poly, add = TRUE, col = scotomaCol, border = scotomaCol)
  }
  if(record$eye == "L") locs$x <- -locs$x
  seen <- locs$level == 1
  notSeen <- locs$level < 1
  if(any(seen)) points(locs$x[seen], locs$y[seen], pch = 19, cex = cexSmall, col = "gray75")
  locs <- locs[notSeen,]
  cols <- rep("#FDAE61", nrow(locs))
  cols[locs$level == 0] <- "#A50026"
  points(locs$x, locs$y, pch = 19, cex = cexBig,  col = cols)
}
# plot for Depth perimetry
showPlotDepth <- function(record, locs, sc, ps, new) {
  cexBig <- sc * 0.75
  colScheme <- c(brewer.pal(brewer.pal.info$maxcolors[row.names(brewer.pal.info) == "RdYlBu"], "RdYlBu")[10:1])
  templatePlot(record$eye, record$bscx, record$bscy, record$rmin,
               record$rmax, record$xmin, record$xmax, record$ymin, record$ymax,
               ps = ps, new = new)
  if(record$eye == "L") locs$x <- -locs$x
  vals <- round(locs$guess - locs$th) + 1
  vals[vals < 1] <- 1
  vals[vals > 10] <- 10
  cols <- colScheme[vals]
  points(locs$x, locs$y, pch = 21, cex = cexBig, bg = cols, col = "#000000")
}
# plot for kinetic perimetry
showPlotKinetic <- function(record, locs, sc, ps, new) {
  cexBig <- sc * 0.75
  templatePlot(record$eye, record$bscx, record$bscy, record$rmin,
               record$rmax, record$xmin, record$xmax, record$ymin, record$ymax,
               ps = ps, new = new)
  if(record$eye == "L") {
    locs$xini <- -locs$xini
    locs$xend <- -locs$xend
  }
  for(i in 1:nrow(locs))
    lines(c(locs$xini[i], locs$xend[i]), c(locs$yini[i], locs$yend[i]), col = "red", cex = cexBig)
  points(locs$xend, locs$yend, pch = 19, col = "red", cex = cexBig)
  points(locs$xini, locs$yini, bg = "white", col = "black", pch = 21, cex = cexBig)
}
# render report
generateReport <- function(record, res, locs) {
  if(!is.null(record)) {
    if(record$testType == "sap")
      return(generateReportSap(record, res))
    if(record$testType == "circle")
      return(generateReportCircle(record, res))
    if(record$testType == "map")
      return(generateReportMap(record, res, locs))
    if(record$testType == "depth")
      return(generateReportDepth(record, res, locs))
    if(record$testType == "kinetic")
      return(generateReportKinetic(record, res, locs))
  }
  return(NULL)
}
# show report for static automated perimetry
generateReportSap <- function(record, res) {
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
# render circle perimetry report
generateReportCircle <- function(record, res) {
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
  npres <- record$npres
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
# render map perimetry report
generateReportMap <- function(record, res, locs) {
  id <- record$id
  eye <- record$eye
  date <- record$date
  time <- record$time
  age <- as.numeric(record$age)
  type <- record$type
  machine <- record$machine
  nstages <- record$nstages
  nscotomata <- record$nscotomata
  npres <- nrow(res)
  # compute response time SD and mean
  rt <- res$time[which(res$seen == TRUE)]
  if(length(rt) > 1) { # can only calculate SD if there are more than 2 response times available
    rtm  <- round(mean(rt))
    rtsd <- round(sd(rt))
  } else rtsd <- rtm <- ""
  # calculate test time and pause time
  tttxt <- secsToMins(res$tt[length(res$tt)])  
  tptxt <- secsToMins(res$tp[length(res$tp)])
  if(rtm != "") rtm <- paste(rtm, "ms")
  if(rtsd != "") rtsd <- paste(rtsd, "ms")
  # computes the area of the tested region and of scotomata
  regionArea <- sapply(1:max(locs$region), function(region) regionArea(locs, record$resolution, region))
  scotomaArea <- sapply(1:max(locs$scotoma), function(scotoma) scotomaArea(locs, record$resolution, scotoma))
  regionArea <- regionArea[order(scotomaArea, decreasing = TRUE)]
  scotomaArea <- scotomaArea[order(scotomaArea, decreasing = TRUE)]
  # patient info
  txt <- paste("<strong>Patient ID:</strong>", id, "<br/>")
  txt <- paste(txt, "<strong>Eye:</strong>", eye, "<br/>")
  txt <- paste(txt, "<strong>Date:</strong>", date, "<br/>")
  txt <- paste(txt, "<strong>Time:</strong>", time, "<br/>")
  txt <- paste(txt, "<strong>Patient Age:</strong>", age, "<br/>")
  txt <- paste(txt, "<strong>Patient Type:</strong>", type, "<br/><br/>")
  # get state text
  txt <- paste(txt, "<strong>Number of stages:</strong>", nstages, "<br/>")
  txt <- paste(txt, "<strong>Presentations:</strong>", npres, "<br/>")
  txt <- paste0(txt, "<strong>Number of Scotomata:</strong> ", nscotomata, "<br/>")
  txt <- paste0(txt, scotomataTableHTML(nscotomata, regionArea, scotomaArea))
  # Response Times
  txt <- paste(txt, "<strong>Mean Response Time:</strong>", rtm, "<br/>")
  txt <- paste(txt, "<strong>SD of Response Time:</strong>", rtsd, "<br/>")
  # test time and pause time
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  return(txt)
}
# render depth perimetry report
generateReportDepth <- function(record, res, locs) {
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
# render kinetic perimetry report
generateReportKinetic <- function(record, res, locs) {
  id <- record$id
  eye <- record$eye
  date <- record$date
  time <- record$time
  age <- as.numeric(record$age)
  type <- record$type
  machine <- record$machine
  mode <- ifelse(record$testMode == "normals", "Normal to path", "Follow edges")
  ddb <- as.numeric(record$dbOffset)
  gh <- as.numeric(record$gh)
  speed	<- record$speed
  resolution <- record$resolution
  offset <- record$offset
  npres <- record$npres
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
  txt <- paste(txt, "<strong>Mode:</strong>", mode, "<br/>")
  txt <- paste(txt, "<strong>Suprathr level:</strong>", ddb, " dB<br/>")
  txt <- paste(txt, "<strong>General height:</strong>", gh, " dB<br/>")
  txt <- paste(txt, "<strong>Speed:</strong>", speed, " dB / s<br/>")
  if(record$testMode == "normals")
    txt <- paste(txt, "<strong>Resolution:</strong>", resolution, " dB / s<br/>")
  else
    txt <- paste(txt, "<strong>Offset:</strong>", offset, " dB / s<br/>")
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
  # width and height in inches
  width  <- 6
  height <- 2.5
  eye <- record$eye
  pdf(file = fname, width = width, height = height)
  scrlist <- mountlayout()
  # plot
  screen(scrlist$plot)
  showPlot(record, locs, cs = 0.5, ps = 6, new = TRUE)
  # info
  screen(scrlist$info)
  dat <- parsetxt(generateReport(record, res, locs))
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
# build a HTML table to describe scotomata
scotomataTableHTML <- function(nscotomata, testArea, scotomaArea) {
  txt <- "<table><tr><th>Scotoma&emsp;</th><th>Region&emsp;</th><th>Scotoma</th></tr>"
  for(scotoma in 1:ifelse(nscotomata > 3, 3, nscotomata))
    txt <- paste0(txt, "<tr><td>", scotoma, "</td><td>",
                  testArea[scotoma], "\u00B0\u00B2</td><td>",
                  scotomaArea[scotoma], "\u00B0\u00B2</td></tr>")
  return(paste0(txt, "</table>"))
}