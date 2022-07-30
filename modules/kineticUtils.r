enableKineticRunElements <- function()
  enableElements(c("close", "kinetic", "target", "tracking", "prior", "par1", "par2", "par3", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
disableKineticRunElements <- function()
  disableElements(c("close", "kinetic", "target", "tracking", "prior", "par1", "par2", "par3", "rmin", "rmax", "xmin", "xmax", "ymin", "ymax"))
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
parseResultsKinetic <- function(received, tt, tp) {
  # TODO
}
# show results of scotoma kinetic perimetry
plotKinetic <- function(locs, runParams, rmin, rmax, xmin, xmax, ymin, ymax) {
  ellipseColor <- "gray92"
  sc <- 0.5
  cexSmall <- sc * 0.5
  cexMedium <- sc * 0.75
  cexBig <- sc * 1.25
  eye <- runParams$eye
  if(eye == "R") bscx <- runParams$bs$x
  else bscx <- -runParams$bs$x
  bscy <- runParams$bs$y
  templatePlot(eye, bscx, bscy, rmin, rmax, xmin, xmax, ymin, ymax)
}
# parse results of scotoma kinetic perimetry
renderResultsKinetic <- function(trialRes, locs) {
  # TODO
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