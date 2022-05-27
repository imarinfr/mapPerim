# show plot
showPlot <- function(locs, record, foveadb, ps = 9, new = FALSE) {
  if(is.null(locs)) return(NULL)
  bsx <- as.numeric(record$bscx)
  bsy <- as.numeric(record$bscy)
  templatePlot(locs = locs, eye = record$eye, bsx = bsx, bsy = bsy, ps = ps, new = new)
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
# get all available reports and sort them by date, then time
getReports <- function(patientTable) {
  fnames <- dir("results/", pattern = "*.csv")
  if(length(fnames) == 0) return(NULL)
  fnames <- paste("results", fnames, sep = "/")
  reports <- do.call(rbind, lapply(fnames, function(ff) {
    dat <- read.csv(ff, stringsAsFactors = FALSE)
    return(dat[,setdiff(names(dat), paste0("l", 1:nrow(grids[[dat$grid[1]]]$locs)))])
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
  fname <- paste0("results/", paste(dat$id, dat$grid, sep = "_"), ".csv")
  record <- read.csv(fname, stringsAsFactors = FALSE)
  record <- record[which(record$date == dat$date[1] & record$time == dat$time[1]),]
  fname <- paste0("results/logs/", paste(dat$id, dat$grid, 
                                            gsub("-", "", record$date),
                                            gsub(":", "", record$time), sep = "_"), ".csv")
  res <- read.csv(fname, stringsAsFactors = FALSE)
  return(list(record = record, res = res))
}
# prepare test results to show next to the plot
generateReport <- function(record, res, npoints) {
  if(!is.null(record)) {
    id <- record$id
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
  } else {
    rtsd <- rtm <- id <- age <- type <- machine <- algorithm <- stopType <- stopValue <- ""
    fp <- fpt <- fpp <- fn <- fnt <- fnp <- npres <- 0
    tttxt <- tptxt <- "00:00"
  }
  if(rtm != "") rtm <- paste(rtm, "ms")
  if(rtsd != "") rtsd <- paste(rtsd, "ms")
  # patient info
  txt <- paste("<strong>Patient ID:</strong>", id, "<br/>")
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
# generate pdf report
savePDF <- function(fname, record, locs, res) {
  # width and height in inches
  width  <- 6
  height <- 2.5
  pdf(file = fname, width = width, height = height)
  scrlist <- mountlayout()
  # plot
  screen(scrlist$plot)
  showPlot(locs, record, record$foveadb, 6, new = TRUE)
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