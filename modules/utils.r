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
    statement <- paste("opiSetBackground", x, y,
                       ifelse(target == "Point", 0, 1),
                       ifelse(tracking == "Off", 0, 1))
  else
    statement <- "opiSetBackground"
  ShinySender$push(title = "opiStatement", message = statement)
  while(ShinyReceiver$empty()) Sys.sleep(0.1)
  return(ShinyReceiver$pop())
}
# signal end of test to patient
signalEndOfTest <- function(machine) {
  msgtxt <- setBackground(machine, 0, 0, 0, 0)
  Sys.sleep(0.25)
  msgtxt <- setBackground(machine, 0, 0, 1, 0)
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
#####################
# Routines for opiApp
#####################
# disable all buttons
disableAll <- function()
  lapply(c("settingsbtn", "gammabtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "depthbtn", "reportbtn"), disable)
# enable all buttons
enableAll <- function()
  lapply(c("settingsbtn", "gammabtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "depthbtn", "reportbtn"), enable)
######################
# Routines for gridgen
######################
# build grid table
buildGridTable <- function(grids)
  return(data.frame("Code" = names(grids),
                    "Name" = sapply(grids, function(gg) gg$name),
                    "Locations" = sapply(grids, function(gg) nrow(gg$locs)),
                    "Waves" = sapply(grids, function(gg) max(gg$locs$w))))
# init locations
initLocs <- function()
  return(data.frame(x = as.numeric(NA), y = as.numeric(NA), w = as.integer(0)))
# assemble grid table
fillPtsTable <- function(locs, readOnly = FALSE) {
  locsOut <- locs
  locsOut <- rhandsontable(locsOut, colHeaders = c("X", "Y", "Wave"),
                           selectCallback = TRUE, height = 300, rowHeaderWidth = 75,
                           readOnly = readOnly, contextMenu = TRUE) %>%
    hot_col(col = 3, format = "1") %>%
    hot_cols(halign = "htRight", valign = "htMiddle") %>%
    hot_context_menu(allowColEdit = FALSE, allowRowEdit = !readOnly)
  return(locsOut)
}
# show grid points
showGrid <- function(locs) {
  templatePlot(locs = locs, eye = "R")
  if(!all(is.na(locs))) {
    cols <- brewer.pal(8, "Dark2")[1:max(locs$w, na.rm = TRUE)]
    cols[1] <- "#000000"
    iszero <- locs$w == 0
    if(any(iszero))  text(locs$x[iszero], locs$y[iszero], ".", cex = 2)
    if(any(!iszero)) text(locs$x[!iszero], locs$y[!iszero], locs$w[!iszero], col = cols[locs$w[!iszero]], cex = 0.75, font = 2)
  }
}
#######################
# Routines for patients
#######################
# show or hide fields
showPatientFields <- function()
  lapply(c("id", "name", "surname", "dob", "gender", "type",
           "osdata", "osbs", "osva", "osrx", "osoverrx", "osbscx", "osbscy", "osbsrx", "osbsry", "osdiagnostic", "oscomments",
           "oddata", "odbs", "odva", "odrx", "odoverrx", "odbscx", "odbscy", "odbsrx", "odbsry", "oddiagnostic", "odcomments",
           "save", "cancel"), showElement)
hidePatientFields <- function()
  lapply(c("id", "name", "surname", "dob", "gender", "type",
           "osdata", "osbs", "osva", "osrx", "osoverrx", "osbscx", "osbscy", "osbsrx", "osbsry", "osdiagnostic", "oscomments",
           "oddata", "odbs", "odva", "odrx", "odoverrx", "odbscx", "odbscy", "odbsrx", "odbsry", "oddiagnostic", "odcomments",
           "save", "cancel"), hideElement)
# enable or disable fields
enableMandatoryFields <- function()
  lapply(c("id", "name", "surname"), enable)
disableMandatoryFields <- function()
  lapply(c("id", "name", "surname"), disable)
# fill table with patient data
fillPatientTable <- function() {
  pat <- patientTable[,1:6]
  pat$dob <- format(as.Date(pat$dob), "%Y-%m-%d")
  names(pat) <- c("ID", "Name", "Surname", "Date of Birth", "Gender", "Type")
  pat <- datatable(pat, selection = "single", rownames = FALSE,
                   options = list(pageLength = 10, lengthChange = FALSE))
  pat <- formatStyle(pat, columns = 0, target = "row", lineHeight = "75%")
}
# fill record with patient data
fillRecord <- function(input) {
  return(data.frame(id           = input$id,
                    name         = input$name,
                    surname      = input$surname,
                    dob          = input$dob,
                    gender       = input$gender,
                    type         = input$type,
                    osva         = input$osva,
                    osrx         = input$osrx,
                    osoverrx     = input$osoverrx,
                    osbscx       = input$osbscx,
                    osbscy       = input$osbscy,
                    osbsrx       = input$osbsrx,
                    osbsry       = input$osbsry,
                    osdiagnostic = input$osdiagnostic,
                    oscomments   = input$oscomments,
                    odva         = input$odva,
                    odrx         = input$odrx,
                    odoverrx     = input$odoverrx,
                    odbscx       = input$odbscx,
                    odbscy       = input$odbscy,
                    odbsrx       = input$odbsrx,
                    odbsry       = input$odbsry,
                    oddiagnostic = input$oddiagnostic,
                    odcomments   = input$odcomments,
                    stringsAsFactors = FALSE))
}
fillPatientFields <- function(session, idx, patientTable) {
  textFields <- c("id", "name", "surname", "type",
                  "osva", "osrx", "osoverrx", "osdiagnostic", "oscomments",
                  "odva", "odrx", "odoverrx", "oddiagnostic", "odcomments")
  numericFields <- c("osbscx", "osbscy", "osbsrx", "osbsry", "odbscx", "odbscy", "odbsrx", "odbsry")
  lapply(textFields, function(field) updateTextInput(session, field, value = patientTable[idx, field]))
  lapply(numericFields, function(field) updateNumericInput(session, field, value = patientTable[idx, field]))
  updateDateInput(session, "dob", value = patientTable$dob[idx])
  updateRadioButtons(session, "gender", selected = patientTable$gender[idx])
}
# save new patient
checkNewPatient <- function(input, patientTable) {
  saveok <- TRUE
  errtxt <- ""
  if(input$id          == "" ||
     input$name        == "" ||
     input$surname     == "" ||
     length(input$dob) == 0  ||
     is.null(input$gender)) {
    return(list(saveok = FALSE, errtxt = "please add mandatory fields: ID, Name, Surname, Date of Birth, and Gender"))
  } else if(input$id %in% patientTable$id) {
    # check that there is no other record with the same ID
    return(list(saveok = FALSE, errtxt = "Duplicated ID number"))
  } else if(input$id %in% patientTable$id) { # for same id, name, and surname needs to be same
    idx <- which(patientTable$id == input$id)
    if(input$name    != patientTable$name[idx] ||
       input$surname != patientTable$surname[idx]) {
      return(list(saveok = FALSE, errtxt = "Records with the same ID must have the same Name, Surname, and Date of Birth"))
    }
  }
  return(list(saveok = TRUE, errtxt = ""))
}
# save new patient
saveNewPatient <- function(input, patientTable) {
  df           <- fillRecord(input)
  df$created   <- format(Sys.time(), "%m/%d/%Y %H:%M:%S")
  df$modified  <- df$created
  patientTable <- rbind(patientTable, df) # append new record
  patientTable <- patientTable[order(patientTable$id),] # sort data
  save(patientTable, file = "config/patientdb.rda")
  return(patientTable)
}
# save modified patient
saveModifiedPatient <- function(input, patientTable) {
  idx                <- input$patientdb_rows_selected         # idx of patient to modify
  df                 <- fillRecord(input)
  df$created         <- patientTable$created[idx]
  df$modified        <- format(Sys.time(), "%m/%d/%Y %H:%M:%S")
  patientTable[idx,] <- df                                    # modify record
  patientTable       <- patientTable[order(patientTable$id),] # sort data by ID
  save(patientTable, file = "config/patientdb.rda")
  return(patientTable)
}
# delete patient
deletePatient <- function(idx, patientTable) {
  patientTable <- patientTable[-idx,] # delete record
  save(patientTable, file = "config/patientdb.rda")
  return(patientTable)
}
# clear all data from fields
clearPatientFields <- function(session) {
  textFields <- c("id", "name", "surname", "type",
                  "osva", "osrx", "osoverrx", "osbscx", "osbscy", "osbsrx", "osbsry", "osdiagnostic", "oscomments",
                  "odva", "odrx", "odoverrx", "odbscx", "odbscy", "odbsrx", "odbsry", "oddiagnostic", "odcomments")
  lapply(textFields, function(field) updateTextInput(session, field, value = ""))
  updateDateInput(session, "dob")
  updateRadioButtons(session, "gender", choices = c("F", "M"), selected = character(), inline = TRUE)
}
# select patient
selectPatient <- function(idx, patientTable)
  return(list(id = patientTable$id[idx],
              name = patientTable$name[idx], surname = patientTable$surname[idx],
              age = getPatientAge(patientTable$dob[idx], Sys.Date()),
              gender = patientTable$gender[idx], type = patientTable$type[idx],
              osbscx = patientTable$osbscx[idx], osbscy = patientTable$osbscy[idx],
              odbscx = patientTable$odbscx[idx], odbscy = patientTable$odbscy[idx]))
# init selected patient
initPatient <- function()
  return(list(id = NA, name = NA, surname = NA, age = NA, gender = NA, type = NA,
              osbscx = NA, osbscy = NA, odbscx = NA, odbscy = NA))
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
#########################################
# Routines for blind-spot search and test
#########################################
parseBsResults <- function(received, tt, tp) {
  x <- as.numeric(received[1])
  y <- as.numeric(received[2])
  seen <- as.logical(received[3])
  time <- as.numeric(received[4])
  done <- as.logical(received[5])
  trackEvents <- ifelse(appParams$machine == "Compass", as.numeric(received[6]), NA)
  motorFails <- ifelse(appParams$machine == "Compass", as.numeric(received[7]), NA)
  pupild <- ifelse(appParams$machine == "Compass", as.numeric(received[8]), NA)
  onset <- received[9]
  return(data.frame(x = x, y = y, seen = seen, time = time, done = done,
                    trackEvents = trackEvents, motorFails = motorFails,
                    pupild = pupild, tt = tt, tp = tp, onset = onset))
}
bsPlot <- function(res, patient, eye, xstep1, ystep1) {
  ptcex <- 1
  if(is.na(eye)) eye <- "R" # default, but once initialized, then the correct eye will be used
  if(eye == "R") {
    bscx <- patient$odbscx
    bscy <- patient$odbscy
  } else {
    bscx <- -patient$osbscx
    bscy <- patient$osbscy
  }
  templateBsPlot(eye)
  points(bscx, bscy, pch = 21, cex = 3 * ptcex, col = "gray75", bg = "gray75")
  if(!is.null(res)) {
    # show current result
    if(eye == "L") res$x <- -res$x
    points(res$x[res$seen], res$y[res$seen], pch = 21, cex = ptcex, col = "black", bg = "white")
    points(res$x[!res$seen], res$y[!res$seen], pch = 21, cex = ptcex, col = "black", bg = "black")
  } else points(ifelse(eye == "R", xstep1, -xstep1), ystep1, pch = 4, cex = ptcex, col = "gray25")
}
# template of the plot to show
templateBsPlot <- function(eye, expf = 1.05, lty = 1, lwd = 1,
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
renderBsResult <- function(trialRes, res) {
  if(is.null(trialRes)) {
    seentxt <- x <- y <- time <- ""
  } else {
    x <- trialRes$x
    y <- trialRes$y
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
    npres <- nseen <- fp <- fpt <- fpp <- fn <- fnt <- fnp <- 0
    tttxt <- tptxt <- "00:00"
  } else {
    npres <- length(res$seen)
    nseen <- sum(res$seen)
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
  if(rtm != "") rtm <- paste(rtm, "ms")
  if(rtsd != "") rtsd <- paste(rtsd, "ms")
  # get state text
  txt <- paste("<strong>Stimulus x:</strong>", x, "<br/>")
  txt <- paste(txt, "<strong>Stimulus y:</strong>", y, "<br/>")
  txt <- paste0(txt, seentxt, "<br/><br/>")
  # Response Times
  txt <- paste(txt, "<strong>Mean Response Time:</strong>", rtm, "<br/>")
  txt <- paste(txt, "<strong>SD of Response Time:</strong>", rtsd, "<br/><br/>")
  # Progress
  txt <- paste(txt, "<strong>Seen:</strong>", nseen, "<br/>")
  txt <- paste(txt, "<strong>Presentations:</strong>", npres, "<br/><br/>")
  # test time and pause time
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  txt <- paste0(txt, "<br/>")
  return(HTML(txt))
}
enableBsRunElements <- function()
  enableElements(c("close", "search", "test", "db", "target", "tracking", "xstep1", "ystep1", "ystep2", "xbig", "xsmall", "ybig", "ysmall"))
disableBsRunElements <- function()
  disableElements(c("close", "search", "test", "db", "target", "tracking", "xstep1", "ystep1", "ystep2", "xbig", "xsmall", "ybig", "ysmall", "save"))
computeBsLocation <- function(res) {
  res <- res[,c("x", "y", "seen")]
  # find reversals
  resx <- res[c(0, cumsum(abs(diff(res$seen)))) <= 5,]
  resy <- res[c(0, cumsum(abs(diff(res$seen)))) > 5,]
  resx <- resx[order(resx$x),]
  resy <- resy[order(resy$y),]
  left <- resx$x[which(diff(resx$seen) == -1)]
  right <- resx$x[which(diff(resx$seen) == 1) + 1]
  bottom <- resy$y[which(diff(resy$seen) == -1)]
  top <- resy$y[which(diff(resy$seen) == 1) + 1]
  return(data.frame(x = (left + right) / 2, y = (bottom + top) / 2))
}
popupResults <- function(seen) {
  if(sum(seen) == 0)
    infoMessage(paste("Blind spot test successful: no seen trials out of", length(seen)))
  else
    errorMessage(paste("Blind spot test failed:", sum(seen), "out of", length(seen), "trials seen"))
}
##########################
# Routines for sap testing
##########################
parseResults <- function(received, type, tt, tp) {
  loc <- as.numeric(received[1])
  x <- as.numeric(received[2])
  y <- as.numeric(received[3])
  level <- as.numeric(received[4])
  seen <- as.logical(received[5])
  time <- as.numeric(received[6])
  done <- as.logical(received[7])
  th <- as.numeric(received[8])
  if(th < appParams$maxStim) th <- appParams$maxStim
  th <- ifelse(th == appParams$maxStim && done && !seen, -2, th)
  trackEvents <- ifelse(appParams$machine == "Compass", as.numeric(received[9]), NA)
  motorFails <- ifelse(appParams$machine == "Compass", as.numeric(received[10]), NA)
  pupild <- ifelse(appParams$machine == "Compass", as.numeric(received[11]), NA)
  onset <- received[12]
  return(data.frame(loc = loc, x = x, y = y, level = level, type = type,
                    seen = seen, time = time, done = done,
                    trackEvents = trackEvents, motorFails = motorFails,
                    pupild = pupild, th = th, tt = tt, tp = tp, onset = onset))
}
resPlot <- function(res, locs, eye, foveadb, patient) {
  if(is.null(locs)) return(NULL)
  ptcex <- 0.5
  alpha <- "CC"
  bglum <- 0.25
  if(is.na(eye)) eye <- "R" # default, but once initialized, then the correct eye will be used
  if(eye == "R") {
    bsx <- patient$odbscx
    bsy <- patient$odbscy
  } else if(eye == "L") {
    bsx <- patient$osbscx
    bsy <- patient$osbscy
  }
  if(all(is.na(patient))) {
    bsx <- 15
    bsy <- -3
  }
  templatePlot(locs, eye, bg = paste0("gray", round(100 * bglum)),
               linCol = "gray50", ellipseColor = "gray10", bsx = bsx, bsy = bsy)
  # unfinished symbols are presented in gray, finished symbols in black
  cols <- brewer.pal(8, "Dark2")[1:max(locs$w, na.rm = TRUE)]
  cols[1] <- "#FFFFFF"
  cols <- paste0(cols, alpha)
  fovcol <- paste0("#FFFFFF", alpha)
  if(!is.null(res)) {
    # show current result
    if(res$type == "F") {
      col <- fovcol
      cex <- 0
    } else {
      if(eye == "L") res$x <- -res$x
      col <- cols[locs$w[res$loc]]
      locs <- locs[-res$loc,]
      cex <- ptcex
    }
    ccol <- (appParams$minStim - res$level) / (appParams$minStim - appParams$maxStim) * (1 - 1.5 * bglum) + 1.5 * bglum
    ccol <- paste0(gray(ccol), alpha)
    draw.circle(res$x, res$y, radius = res$size / 2, col = ccol, border = NA)
    points(res$x, res$y, pch = 19, cex = cex, col = col)
  }
  text(0, 0, foveadb, col = fovcol, font = 2)
  isna <- is.na(locs$th)
  if(any(isna))  points(locs$x[isna], locs$y[isna], pch = 19, cex = ptcex, col = cols[locs$w[isna]])
  if(any(!isna)) text(locs$x[!isna], locs$y[!isna], locs$th[!isna], col = cols[locs$w[!isna]], font = 2)
}
falsePositivePars <- function(locs, eye) {
  db <- 50
  # generate an invisible stimulus
  loc <- sample(1:nrow(locs), 1)
  x <- ifelse(eye == "L", -locs$x[loc], locs$x[loc])
  y <- locs$y[loc]
  return(data.frame(loc = loc, x = x, y = y, db = db))
}
falseNegativePars <- function(locs, res, eye) {
  # keep only the dimmest stimulus and select one at random
  res <- res[res$type == "N" & res$seen & res$level >= 20, c("x", "y", "level")]
  if(nrow(res) == 0) return(NULL)
  ur <- unique(res[,c("x", "y")])
  for(i in 1:nrow(ur))
    res$db[i] <- min(res$level[which(res$x == ur$x[i] & res$y == ur$y[i])])
  res <- unique(res[,c("x", "y", "db")])
  idx <- sample(1:nrow(res), 1)
  db <- ifelse(res$db[idx] < 5, 0, res$db[idx] - 5) # TODO criterion. So far, I subtract 5 db
  x <- res$x[idx]
  y <- res$y[idx]
  if(eye == "L") locs$x <- -locs$x
  loc <- which(locs$x == x & locs$y == y)
  # generate a very visible stimulus
  return(data.frame(loc = loc, x = x, y = y, db = db))
}
enableElements <- function(ids) lapply(ids, enable)
disableElements <- function(ids) lapply(ids, disable)
enableRunElements <- function()
  enableElements(c("close", "fovea", "run", "grid", "perimetry", "algorithm", "xfix", "target", "tracking"))
disableRunElements <- function()
  disableElements(c("close", "fovea", "run", "grid", "perimetry", "algorithm", "xfix", "target", "tracking", "save", "cancel"))
# prepare test results to show next to the plot
renderResult <- function(trialRes, res, npoints) {
  if(is.null(trialRes)) {
    seentxt <- level <- x <- y <- time <- ""
  } else {
    x <- trialRes$x
    y <- trialRes$y
    level <- trialRes$level
    time <- trialRes$time
    seen <- trialRes$seen
    if(trialRes$type == "N" | trialRes$type == "F")
      seentxt <- paste("Stimulus")
    else if(trialRes$type == "FP")
      seentxt <- paste("FP trial")
    else if(trialRes$type == "FN")
      seentxt <- paste("FN trial")
    if(seen) {
      seentxt <- paste(seentxt, "<strong>seen</strong>", "in", time, "ms")
    } else
      seentxt <- paste(seentxt, "<strong>not seen</strong>")
  }
  if(sum(res$type == "N") == 0) {
    rtsd <- rtm <- ""
    npres <- nfinished <- fp <- fpt <- fpp <- fn <- fnt <- fnp <- 0
    tttxt <- tptxt <- "00:00"
  } else {
    npres <- sum(res$type == "N")
    nfinished <- sum(res$type == "N" & res$done)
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
  # False positives and negatives
  txt <- paste(txt, "<strong>False Positives:</strong>", fp, "of", fpt)
  txt <- paste0(txt, " (", fpp, "%)<br/>")
  txt <- paste(txt, "<strong>False Negatives:</strong>", fn, "of", fnt)
  txt <- paste0(txt, " (", fnp, "%)<br/><br/>")
  # Response Times
  txt <- paste(txt, "<strong>Mean Response Time:</strong>", rtm, "<br/>")
  txt <- paste(txt, "<strong>SD of Response Time:</strong>", rtsd, "<br/><br/>")
  # Progress
  txt <- paste(txt, "<strong>Finished:</strong>", nfinished, "of", npoints)
  txt <- paste0(txt, " (", round(100 * nfinished / npoints), "%)<br/>")
  txt <- paste(txt, "<strong>Presentations:</strong>", npres, "<br/><br/>")
  # test time and pause time
  txt <- paste(txt, "<strong>Test Time (mm:ss):</strong>",  tttxt, "<br/>")
  txt <- paste(txt, "<strong>Pause Time (mm:ss):</strong>", tptxt, "<br/>")
  txt <- paste0(txt, "<br/>")
  return(HTML(txt))
}
# prepare results to save
prepareToSave <- function(patient, appParams, algorithm, grid, runParams, tracking,
                          tdate, ttime, comments, res, foveadb, locs) {
  dat <- data.frame(id = patient$id, eye = runParams$eye, date = tdate, time = ttime, age = patient$age,
                    type = patient$type, machine = appParams$machine, grid = grid,
                    algorithm = algorithm, size = appParams$size,
                    presTime = appParams$presTime, respWin = appParams$respWin,
                    minStim = appParams$minStim, maxStim = appParams$maxStim,
                    stopType = ifelse(algorithm == "ZEST", appParams$stopType, ""),
                    stopValue = ifelse(algorithm == "ZEST", appParams$stopValue, ""),
                    maxSeen = ifelse(algorithm == "ZEST", appParams$maxSeen, ""),
                    minNotSeen = ifelse(algorithm == "ZEST", appParams$minNotSeen, ""),
                    stimChoice = ifelse(algorithm == "ZEST", appParams$stimChoice, ""),
                    guess = appParams$guess, priorSd = appParams$priorSd, tracking = tracking,
                    prlx = runParams$prl$x, prly = runParams$prl$y,
                    onhx = runParams$onh$x, onhy = runParams$onh$y,
                    bscx = ifelse(runParams$eye == "R", patient$odbscx, patient$osbscx),
                    bscy = ifelse(runParams$eye == "R", patient$odbscy, patient$osbscy),
                    fp = NA, fpt = NA, fpr = NA, fn = NA, fnt = NA, fnr = NA,
                    npres = NA, respTimeMean = NA, respTimeSd = NA,
                    duration = NA, pause = NA, comments = comments, foveadb = NA)
  # test and pause time
  dat$duration <- secsToMins(res$tt[length(res$tt)])
  dat$pause <- secsToMins(res$tp[length(res$tp)])
  # false positive and false negatives
  dat$fp  <- sum(res$type == "FP" & res$seen)
  dat$fpt <- sum(res$type == "FP")
  dat$fpr <- ifelse(dat$fpt == 0, 0, dat$fp / dat$fpt)
  dat$fn  <- sum(res$type == "FN" & !res$seen)
  dat$fnt <- sum(res$type == "FN")
  dat$fnr <- ifelse(dat$fnt == 0, 0, dat$fn / dat$fnt)
  # compute response time SD and mean
  rt <- res$time[which(res$type == "N" & res$seen == TRUE)]
  dat$respTimeMean <- round(mean(rt))
  dat$respTimeSd <- round(sd(rt))
  # number of presentations and responses below 150 ms and above 600 ms
  dat$npres <- sum(res$type == "N")
  if(!is.null(foveadb)) dat$foveadb <- foveadb
  # get results for each location
  dat[,paste0("l", 1:nrow(locs))] <- locs$th
  return(dat)
}
#####################
# Routines for report
#####################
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