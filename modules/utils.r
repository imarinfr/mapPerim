##############
# opiApp utils
##############
# disable all buttons
disableAll <- function()
  lapply(c("settingsbtn", "gammabtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "enfacebtn", "depthbtn", "kineticbtn", "reportbtn"), disable)
# enable all buttons
enableAll <- function()
  lapply(c("settingsbtn", "gammabtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "enfacebtn", "depthbtn", "kineticbtn", "reportbtn"), enable)
#######################
# Multipurpose routines
#######################
# error text
errortxt <- function(txt) return(paste("<span style=\"color:#FF0000\">", txt, "</span>"))
# error message
errorMessage <- function(txt) {
  showModal(modalDialog(
    title = HTML("<span style = 'color:red'>Error Message</span>"),
    HTML(paste0("<span style = 'color:red'>", txt, "</span>")),
    easyClose = TRUE))
}
# parse comma separated text to create a table
parseTextTable <- function(tab, sep = ",") {
  # first row is column names, then numeric values or strings
  nam <- unlist(strsplit(tab[1], sep))
  ncol <- length(nam)
  nrow <- length(tab) - 1
  tab  <- as.numeric(unlist(strsplit(tab[2:length(tab)], sep)))
  tab  <- data.frame(matrix(tab, ncol = ncol, byrow = TRUE))
  names(tab) <- nam
  return(tab)
}
# error message
infoMessage <- function(txt) {
  showModal(modalDialog(
    title = HTML("<span style = 'color:black'>Information Message</span>"),
    HTML(paste0("<span style = 'color:black'>", txt, "</span>")),
    easyClose = TRUE))
}
# init selected patient
initPatient <- function()
  return(list(id = NA, name = NA, surname = NA, age = NA, gender = NA, type = NA,
              osbscx = NA, osbscy = NA, osgh = NA, odbscx = NA, odbscy = NA, odgh = NA))
# init run parameters patient
initRunParams <- function()
  return(list(eye = "R", bs = data.frame(x = 15, y = -3),
              prl = data.frame(x = 0, y = 0),
              onh = data.frame(x = 15, y = -3), gh = 0))
# get patient's age
getPatientAge <- function(dob, date) {
  dob  <- as.POSIXlt(dob)
  date <- as.POSIXlt(date)
  age  <- date$year - dob$year
  # if month of DoB has not been reached yet, then a year younger
  idx <- which(date$mon < dob$mon)
  if(length(idx) > 0) age[idx]  <- age[idx] - 1
  # if same month as DoB but day has not been reached, then a year younger
  idx <- which(date$mon == dob$mon & date$mday < dob$mday)
  if(length(idx) > 0) age[idx]  <- age[idx] - 1
  return(age)
}
# get mean normal sensitivity
getMeanNormalSensitivity <- function(locs, age) {
  coords <- locmaps$p24d2$coord
  coords$s <- c(normvals$sunyiu_24d2$agem$model(age))
  coords <- coords[!is.na(coords$s),]
  th <- rep(NA, nrow(locs))
  for(i in 1:nrow(locs)) {
    dist <- sqrt((locs$x[i] - coords$x)^2 + (locs$y[i] - coords$y)^2)
    idx <- order(dist)[1:4]
    dist <- dist[idx]
    s <- coords$s[idx]
    if(any(dist == 0) || sum(dist <= 6) < 2)
      th[i] <- s[which.min(dist)]
    else
      th[i] <- weighted.mean(s, 1 / dist)
  }
  return(th)
}
# set background
setBackground <- function(machine, x, y, target, tracking) {
  if(machine == "Compass")
    statement <- paste("opiSetBackground", x, y, target, ifelse(tracking == "Off", 0, 1))
  else
    statement <- "opiSetBackground"
  ShinySender$push(title = "opiStatement", message = statement)
  while(ShinyReceiver$empty()) Sys.sleep(0.1)
  return(ShinyReceiver$pop())
}
# signal end of test to patient
signalEndOfTest <- function(machine) {
  msgtxt <- setBackground(machine, 0, 0, 0, "Off")
  Sys.sleep(0.25)
  msgtxt <- setBackground(machine, 0, 0, 1, "Off")
  Sys.sleep(0.25)
}
# format seconds to mm:ss
secsToMins <- function(secs) {
  mm <- as.character(secs %/% 60)
  ss <- as.character(floor((secs / 60 - secs %/% 60) * 60))
  if(nchar(mm) == 1) mm <- paste0("0", mm)
  if(nchar(ss) == 1) ss <- paste0("0", ss)
  return(paste(mm, ss, sep = ":"))
}
# fill table with circle tests for the patient
fillPriorTestTable <- function(patient, prior) {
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
formatPriorTestTable <- function(priorTable) {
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
# prepare a false positive trial
falsePositivePars <- function(locs, eye) {
  db <- 50
  # generate an invisible stimulus
  loc <- sample(1:nrow(locs), 1)
  x <- locs$x[loc]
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
  db <- ifelse(res$db[idx] < 5, 0, res$db[idx] - 5)
  x <- res$x[idx]
  y <- res$y[idx]
  loc <- which(locs$x == x & locs$y == y)
  # generate a very visible stimulus
  return(data.frame(loc = loc, x = x, y = y, db = db))
}
##########################################
# Routines for server-client communication
##########################################
parseInitResults <- function(patient, received) {
  prl <- data.frame(x = as.numeric(received[1]), y = as.numeric(received[2]))
  onh <- data.frame(x = as.numeric(received[3]), y = as.numeric(received[4]))
  eye <- ifelse(onh$x >= 0, "R", "L")
  fname <- paste0("results/images/", patient$id, "_",
                  ifelse(eye == "R", "OD", "OS"),
                  format(Sys.time(), "_%Y%m%d_%H%M%S"), ".jpg")
  if(length(received) > 4)
    writeBin(as.raw(as.integer(paste0("0x", received[5:length(received)]))), fname)
  if(eye == "R") {
    bs <- data.frame(x = patient$odbscx, y = patient$odbscy)
    gh <- patient$odgh
  } else {
    bs <- data.frame(x = patient$osbscx, y = patient$osbscy)
    prl$x <- -prl$x
    onh$x <- -onh$x
    gh <- patient$osgh
  }
  return(list(eye = eye, bs = bs, prl = prl, onh = onh, gh = gh))
}
parsePatientOutput <- function(patient) {
  if(is.na(patient$id)) txt <- errortxt("Please select a patient first")
  else {
    txt <- paste0("<strong>Patient ID:</strong> ", patient$id, "</br>")
    txt <- paste0(txt, " <strong>Name:</strong> ",  patient$name, " ", patient$surname, "</br>")
    txt <- paste0(txt, " <strong>Age:</strong> ", patient$age, "</br>")
    txt <- paste0(txt, " <strong>Gender:</strong> ", patient$gender, "</br>")
    txt <- paste0(txt, "<strong>Type:</strong> ", patient$type)
  }
  return(HTML(txt))
}
parseRunParams <- function(runParams) {
  if(is.na(runParams$eye)) txt <- ""
  else {
    if(runParams$eye == "R")
      txt <- paste0("<strong>Eye:</strong> Right</br>")
    else
      txt <- paste0("<strong>Eye:</strong> Left</br>")
    txt <- paste0(txt, " <strong>GH:</strong> ",  round(runParams$gh, 1), "</br>")
    txt <- paste0(txt, " <strong>PRL:</strong> (",  round(runParams$prl$x, 1), ", ", round(runParams$prl$y, 1), ")</br>")
    txt <- paste0(txt, " <strong>ONH:</strong> (",  round(runParams$onh$x, 1), ", ", round(runParams$onh$y, 1), ")</br>")
    txt <- paste0(txt, " <strong>Blind spot:</strong> (",  round(runParams$bs$x, 1), ", ", round(runParams$bs$y, 1), ")")
  }
  return(HTML(txt))
}
################
# Plot templates
################
# plot template for blind spot search
templatePlotBs <- function(eye, expf = 1.05, lty = 1, lwd = 1,
                           bg = "white", ps = 9, linCol = "lightgray",
                           new = FALSE) {
  rad <- 1.5
  par(mar = c(0, 0, 0, 0), bg = bg, ps = ps, new = new)
  if(eye == "R") xlim <- c(-5, 30)
  else xlim <- c(-30, 5)
  ylim <- c(-20, 15)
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
# plot template for static automated perimetry
templatePlotSap <- function(locs, eye, expf = 1.05, lty = 1, lwd = 1,
                            bg = "white", ps = 9, linCol = "lightgray",
                            bscx = 15, bscy = -3, ellipseColor = "gray92",
                            new = FALSE) {
  rad <- 1.5
  par(mar = c(0, 0, 0, 0), bg = bg, ps = ps, new = new)
  if(eye == "L") bscx <- -bscx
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
  draw.ellipse(bscx, bscy, 2.75, 3.75, col = ellipseColor, border = ellipseColor)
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
  draw.ellipse(bscx, bscy, 2.75, 3.75, col = ellipseColor, border = ellipseColor)
}
# plot template for circle perimetry
templatePlotCircle <- function(eye, bscx, bscy, xlim = c(-5, 30), ylim = c(-20, 15),
                               expf = 1.05, lty = 1, lwd = 1,
                               bg = "white", ps = 9, linCol = "lightgray",
                               ellipseColor = "gray92", new = FALSE) {
  rad <- 1.5
  par(mar = c(0, 0, 0, 0), bg = bg, ps = ps, new = new)
  if(eye == "L") {
    bscx <- -bscx
    xlim <- -xlim[2:1]
  }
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
  draw.ellipse(bscx, bscy, 2.75, 3.75, col = ellipseColor, border = ellipseColor)
}
# plot template for map, depth, and kinetic perimetry
templatePlot <- function(eye, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax,
                            xlim = c(-30, 30), ylim = c(-30, 30),
                            expf = 1.05, lty = 1, lwd = 1, ltyBdry = 2,
                            bg = "white", ps = 9, linCol = "lightgray",
                            ellipseColor = "gray92", new = FALSE) {
  if(is.na(rmin)) rmin <- 6
  if(is.na(rmax)) rmax <- 30
  if(is.na(xmin)) xmin <- -100
  if(is.na(xmax)) xmax <- 100
  if(is.na(ymin)) ymin <- -100
  if(is.na(ymax)) ymax <- 100
  rad <- 1.5
  par(mar = c(0, 0, 0, 0), bg = bg, ps = ps, new = new)
  bshull <- innerHull(bscx, bscy)
  if(eye == "L") {
    bscx <- -bscx
    xlim <- -xlim[2:1]
    bshull$x <- -bshull$x
    bshull$x <- bshull$x[length(bshull$x):1]
    bshull$y <- bshull$y[length(bshull$x):1]
  }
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
  plot(owin(poly = bshull), add = TRUE, col = ellipseColor, border = ellipseColor)
  # adaptive test limits
  plot(intersect.owin(setminus.owin(owin(poly = circularHull(0, 0, rmax + OFFSET)),
                                    owin(poly = circularHull(bscx, bscy, rmin - OFFSET))),
                      owin(xrange = c(xmin - OFFSET, xmax + OFFSET),
                           yrange = c(ymin - OFFSET, ymax + OFFSET))), add = TRUE, lty = ltyBdry)
}