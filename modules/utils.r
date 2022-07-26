##############
# opiApp utils
##############
# disable all buttons
disableAll <- function()
  lapply(c("settingsbtn", "gammabtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "depthbtn", "kineticbtn", "reportbtn"), disable)
# enable all buttons
enableAll <- function()
  lapply(c("settingsbtn", "gammabtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "depthbtn", "kineticbtn", "reportbtn"), enable)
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
# init selected patient
initPatient <- function()
  return(list(id = NA, name = NA, surname = NA, age = NA, gender = NA, type = NA,
              osbscx = NA, osbscy = NA, odbscx = NA, odbscy = NA))
# init run parameters patient
initRunParams <- function()
  return(list(eye = "R", bs = data.frame(x = 15, y = -3),
              prl = data.frame(x = 0, y = 0),
              onh = data.frame(x = 15, y = -3)))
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
      txt <- paste0("<strong>Eye:</strong> Right</br>")
    else
      txt <- paste0("<strong>Eye:</strong> Left</br>")
    txt <- paste0(txt, " <strong>PRL:</strong> (",  round(runParams$prl$x, 1), ", ", round(runParams$prl$y, 1), ")</br>")
    txt <- paste0(txt, " <strong>ONH:</strong> (",  round(runParams$onh$x, 1), ", ", round(runParams$onh$y, 1), ")</br>")
    txt <- paste0(txt, " <strong>Blind spot:</strong> (",  round(runParams$bs$x, 1), ", ", round(runParams$bs$y, 1), ")")
  }
  return(HTML(txt))
}