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
# error message
infoMessage <- function(txt) {
  showModal(modalDialog(
    title = HTML("<span style = 'color:black'>Information Message</span>"),
    HTML(paste0("<span style = 'color:black'>", txt, "</span>")),
    easyClose = TRUE))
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
# template of the plot to show
templatePlot <- function(locs, eye, expf = 1.05, lty = 1, lwd = 1,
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
# format seconds to mm:ss
secsToMins <- function(secs) {
  mm <- as.character(secs %/% 60)
  ss <- as.character(floor((secs / 60 - secs %/% 60) * 60))
  if(nchar(mm) == 1) mm <- paste0("0", mm)
  if(nchar(ss) == 1) ss <- paste0("0", ss)
  return(paste(mm, ss, sep = ":"))
}
##########################################
# Routines for server-client communication
##########################################
parseInitResults <- function(patient, received) {
  prl <- data.frame(x = as.numeric(received[1]), y = as.numeric(received[2]))
  onh <- data.frame(x = as.numeric(received[3]), y = as.numeric(received[4]))
  eye <- ifelse(onh$x >= 0, "R", "L")
  if(eye == "R") {
    bs <- data.frame(x = patient$odbscx, y = patient$odbscy)
  } else {
    bs <- data.frame(x = patient$osbscx, y = patient$osbscy)
    prl$x <- -prl$x
    onh$x <- -onh$x
  }
  return(list(eye = eye, bs = bs, prl = prl, onh = onh))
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
      txt <- paste0("<strong>Eye:</strong> Right. ")
    else
      txt <- paste0("<strong>Eye:</strong> Left. ")
    txt <- paste0(txt, " <strong>Blind spot:</strong> (",  round(runParams$bs$x, 1), ", ", round(runParams$bs$y, 1), ")</br>")
    txt <- paste0(txt, " <strong>PRL:</strong> (",  round(runParams$prl$x, 1), ", ", round(runParams$prl$y, 1), "). ")
    txt <- paste0(txt, " <strong>ONH:</strong> (",  round(runParams$onh$x, 1), ", ", round(runParams$onh$y, 1), ")")
  }
  return(HTML(txt))
}

##############
# opiApp utils
##############
# disable all buttons
disableAll <- function()
  lapply(c("settingsbtn", "gammabtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "depthbtn", "reportbtn"), disable)
# enable all buttons
enableAll <- function()
  lapply(c("settingsbtn", "gammabtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "depthbtn", "reportbtn"), enable)