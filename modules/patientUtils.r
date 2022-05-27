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