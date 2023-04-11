enfaceUI <- function(id) {
  ns <- NS(id)
  targets <- list("Point" = 0, "Square" = 1)
  tagList(
    fluidRow(
      column(8,
        fluidRow(
          column(5,
            htmlOutput(ns("patient")),
            htmlOutput(ns("initInfo")),
          ),
          column(7,
            fluidRow(
              column(7, selectInput(ns("target"), "Fixation target", choices = targets, selected = 0)),
              column(5, disabled(numericInput(ns("size"), "Size", value = appParams$size)))
            ),
            fluidRow(
              column(4, numericInput(ns("nreps"), "Reps", value = appParams$nreps, min = 1, max = 5)),
              column(4, numericInput(ns("npts"), "Points", value = appParams$npts, min = 1, max = 20)),
              column(4, numericInput(ns("offset"), "Offset", value = appParams$eoffset, min = 1, max = 3))
            ),
            fluidRow(
              column(4, numericInput(ns("ddb"), "\u0394dB", value = appParams$ddb)),
              column(4, numericInput(ns("extent"), "Extent", value = appParams$eextent, min = 0)),
              column(4, numericInput(ns("resolution"), "Res (\u00B0)", value = appParams$resolution, min = 0.2))
            ),
            fluidRow(
              column(12, sliderInput(ns("position"), "Position", min = 0, max = 1, value = appParams$position, step = 0.1, ticks = FALSE))
            )
          )
        )
      ),
      column(4,
        fluidRow(
          column(7, radioButtons(ns("tracking"), "Tracking", choices = c("On", "Off"), selected = "On", inline = TRUE)),
          column(4,
            if(is.na(patient()$id)) {
              shinyDirButton(ns("dir"), "Folder", "Select a directory with enface files", buttonType = "primary", disabled = TRUE)
            } else {
              shinyDirButton(ns("dir"), "Folder", "Select a directory with enface files", buttonType = "primary")
            }
          )
        ),
        br(),
        fluidRow(
          column(12, div(dataTableOutput(ns("fileTable")), style = "font-size: 70%"))
        )
      )
    ),
    fluidRow(
      column(2, numericInput(ns("rmin"), "R min", value = appParams$rmin, min = 1)),
      column(2, numericInput(ns("rmax"), "R max", value = appParams$rmax, min = 8)),
      column(2, numericInput(ns("xmin"), "X min", value = appParams$xmin, max = 0)),
      column(2, numericInput(ns("xmax"), "X max", value = appParams$xmax, min = 0)),
      column(2, numericInput(ns("ymin"), "Y min", value = appParams$ymin, max = 0)),
      column(2, numericInput(ns("ymax"), "Y max", value = appParams$ymax, min = 0))
    ),
    fluidRow(column(12, htmlOutput(ns("msgconn")))),
    fluidRow(
      column(2,
        if(is.na(patient()$id)) {
          actionButton(ns("init"),  label = "Start OPI", width = "100%", disabled = TRUE)
        } else {
          actionButton(ns("init"),  label = "Start OPI", width = "100%")
        }
      ),
      column(4, align = "center",
        actionButton(ns("enface"), label = "Start Test", width = "70%", disabled = TRUE)
      ),
      column(2, actionButton(ns("close"), label = "Close OPI", width = "100%",  disabled = TRUE)),
      column(4, align = "center",
        actionButton(ns("pause"), label = "Pause", width = "45%",  disabled = TRUE),
        actionButton(ns("stop"), label = "Stop", width = "45%",  disabled = TRUE)
      )
    ),
    fluidRow(br(),
      column(8, plotOutput(ns("plotres"))),
      column(4, htmlOutput(ns("textres")))
    )
  )
}

enface <- function(input, output, session) {
  ns <- session$ns
  path <- NULL
  defaultPath <- "/Users/imarinfr/06.optocom/01.projects/02.Swanson/05.OCT2Perimetry/00.data/original/SA2 CSV files PWG"
  shinyDirChoose(input, "dir", roots = getVolumes()(),
                 filetypes = c("", "txt", "csv"), session = session, allowDirCreate = FALSE)
  dir <- reactive(input$dir)
  fnames <- NULL
  tsel <- reactive(!is.null(input$fileTable_rows_selected))
  row <- NULL
  fileTable <- reactiveVal(NULL)
  fileTableProxy  <- dataTableProxy("fileTable")
  msg <- reactiveVal("Press Start OPI")
  resTrial <- reactiveVal(NULL)
  running <- FALSE
  finished <- reactiveVal(FALSE)
  state <- NA
  alg <- reactiveVal(NULL)
  # define routine to initialized all run control variables
  tp0 <- tt <- tp <- tt0 <- NULL
  systime <- NA
  #########
  # Outputs
  #########
  output$patient <- renderUI(parsePatientOutput(patient()))
  output$initInfo <- renderUI(parseRunParams(runParams()))
  output$fileTable <- renderDataTable(fileTable())
  output$msgconn <- renderText(msg())
  output$plotres <- renderPlot(plotEnface(alg(), runParams(), input$rmin, input$rmax,
                                       input$xmin, input$xmax, input$ymin, input$ymax))
  output$textres <- renderUI(renderResultsEnface(resTrial(), alg()))
  ###############################
  # select enface folder and file
  ###############################
  observe({
    fnames <<- NULL
    fileTable(NULL)
  }) %>% bindEvent(is.na(patient()))
  observe({
    if(!"path" %in% names(dir())) return()
    path <- file.path(paste(unlist(dir()$path), collapse = .Platform$file.sep))
    #path <- defaultPath #### DELETE EVENTUALLY
    table <- data.frame(fnames = list.files(path, pattern = "\\.txt$"))
    fnames <<- paste(path, table$fnames, sep = "/")
    names(table) <- c("File Name")
    table <- datatable(table, selection = "single", rownames = FALSE,
                       options = list(pageLength = 5, lengthChange = FALSE))
    table <- formatStyle(table, columns = 0, target = "row", lineHeight = "75%")
    fileTable(table)
  }) %>% bindEvent(input$dir, ignoreInit = TRUE)
  # selected prior test
  observe({ # check if a patient has been selected or deselected
    if(!running) {
      if(tsel()) {
        row <<- input$fileTable_rows_selected
        if(checkInput()) fillPars()
      } else {
        alg(NULL)
        disableElements("enface")
      }
    } else selectRows(fileTableProxy, row)
  }) %>% bindEvent(tsel(), ignoreInit = TRUE)
  # change resolution, boundary parameters, etc
  observe({
    req(checkInput())
    if(input$nreps < 1)
    if(tsel()) fillPars()
  }) %>% bindEvent(input$nreps, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$npts, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$position, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$offset, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$ddb, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$resolution, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$extent, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$size, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$rmin, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$rmax, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$xmin, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$xmax, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$ymin, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$ymax, ignoreInit = TRUE)
  ##############
  # main control
  ##############
  # schedule running a trial step or receiving its results
  observe({
    invalidateLater(100)
    req(running)
    if(state == "run") { # run trial
      runStep()
      state <<- "read"
    } else if(state == "read"){ # read results
      if(getTrialResults()) {
        if(alg()$stage == TYPE[2])
          showModal(modalDialog(
            title = paste("Enface algorithm update"),
            "Results saved. 'Continue' to nasal step or 'Stop'?",
            footer = tagList(actionButton(ns("nasalOK"), "Continue"),
                             actionButton(ns("nasalCancel"), "Stop"))))
        else {
          running <<- FALSE
          finished(TRUE)
        }
        state <<- "iddle"
      }
      if(state != "iddle") state <<- "run"
    }
  })
  # if OK to start enface perimetry
  observe({
    nasalStage()
    state <<- "run"
    removeModal()
  }) %>% bindEvent(input$nasalOK, ignoreInit = TRUE)
  # stop enface perimetry before next stage
  observe({
    running <<- FALSE
    finished(TRUE)
  }) %>% bindEvent(input$nasalCancel, ignoreInit = TRUE)
  # pause test halfway through
  observe({
    running <<- !running
    if(running) {
      tp <<- tp + as.numeric(difftime(Sys.time(), tp0, units = "secs"))
      updateActionButton(session, "pause", label = "Pause")
      msg("Continuing test ...")
    } else {
      tp0 <<- Sys.time()
      updateActionButton(session, "pause", label = "Continue")
      msg("Test paused. Press 'Continue' to restart the test")
    }
  }) %>% bindEvent(input$pause, ignoreInit = TRUE)
  # stop test halfway through
  observe({
    running <<- FALSE
    showModal(modalDialog(
      title = "Are you sure you want to terminate the test?",
      "Press TERMINATE to cancel",
      footer = tagList(actionButton(ns("stopOK"), "Stop test"), actionButton(ns("stopContinue"), "Continue test"))
    ))
  }) %>% bindEvent(input$stop, ignoreInit = TRUE)
  # confirm terminate test?
  observe({ # terminate test
    if(state == "read") { # read results
      getTrialResults()
      state <<- "run"
    }
    msg(errortxt("Run stopped"))
    enableEnfaceRunElements()
    disableElements(c("pause", "stop"))
    removeModal()
  }) %>% bindEvent(input$stopOK, ignoreInit = TRUE)
  # or continue?
  observe({ # continue test
    running <<- TRUE
    msg("Continuing test ...")
    removeModal()
  }) %>% bindEvent(input$stopContinue, ignoreInit = TRUE)
  ########
  # Events
  ########
  # initialize OPI
  observe({
    # Initialize OPI server
    showModal(modalDialog(title = "OPI connection", "Initializing OPI", footer = NULL))
    ShinySender$reset()
    ShinyReceiver$reset()
    # initialize server
    source("modules/enfaceServer.r", local = TRUE)
    then(server,
         onFulfilled = function() print("OPI server closed"),
         onRejected = function(e) print(e$message))
    print("OPI server open")
    statement <- paste("opiInit", appParams$machine)
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      while(ShinyReceiver$empty()) Sys.sleep(0.1)
      received <- strsplit(ShinyReceiver$pop()$message, split = " ")[[1]]
      if(length(received) == 4)
        runParams(parseInitResults(patient(), received))
      else msg(errortxt("Wrong number of parameters received"))
      initRunVariables()
      opiInitialized(TRUE)
      disableElements("init")
      enableElements("close")
      if(!is.null(alg()$locs)) enableElements("enface")
      msg(msgtxt$message)
    } else {
      ShinySender$push(title = "CMD", message = "opiClose")
      while(ShinyReceiver$empty()) Sys.sleep(0.1)
      opiInitialized(FALSE)
      msg(errortxt(msgtxt$message))
    }
    removeModal()
    Sys.sleep(0.25)
  }) %>% bindEvent(input$init, ignoreInit = TRUE)
  # close OPI connection
  observe({
    disableElements(c("close", "enface"))
    enableElements("init")
    ShinySender$push(title = "CMD", message = "opiClose")
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msg(ShinyReceiver$pop()$message)
    opiInitialized(FALSE)
    ShinySender$reset()
    ShinyReceiver$reset()
  }) %>% bindEvent(input$close, ignoreInit = TRUE)
  # start enface perimetry
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title == "OK") {
      showModal(modalDialog(
        title = paste("Start the enface perimetry in eye", runParams()$eye),
        "Press 'Start' when ready or 'Cancel'",
        footer = tagList(actionButton(ns("enfaceOK"), "Start"),
                         actionButton(ns("enfaceCancel"), "Cancel"))
      ))
    } else {
      msg(errortxt(msgtxt$message))
      removeModal()
    }
  }) %>% bindEvent(input$enface, ignoreInit = TRUE)
  # if OK to start enface perimetry
  observe({
    statement <- paste("opiEnfaceInit", runParams()$eye, input$nreps)
    ShinySender$push(title = "opiStatement", message = statement)
    sendLocsEnface(alg()$locs)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      statement <- paste("opiEnfaceOpenNewLocs")
      ShinySender$push(title = "opiStatement", message = statement)
      sendNewLocsEnface(which(alg()$locs$stage == "oct"))
      while(ShinyReceiver$empty()) Sys.sleep(0.1)
      msgtxt <- ShinyReceiver$pop()
      if(msgtxt$title == "OK") {
        disableEnfaceRunElements()
        enableElements(c("pause", "stop"))
        msg(paste("Running scotoma enface perimetry for eye", runParams()$eye))
        initRunVariables()
        running <<- TRUE
        } else msg(errortxt(msgtxt$message))
    } else msg(errortxt(msgtxt$message))
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$enfaceOK, ignoreInit = TRUE)
  # cancel enface perimetry
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title != "OK") {
      msg(errortxt(msgtxt$message))
    }
    msg("Scotoma enface perimetry cancelled")
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$enfaceCancel, ignoreInit = TRUE)
  # When test finishes
  observe({
    req(finished())
    if(state == "read") { # read results
      getTrialResults()
      state <<- "run"
    }
    showModal(modalDialog(
      textInput(ns("comments"), "Comments", value = input$comments),
      title = "The test finished successfully", "Press save to continue",
      footer = tagList(actionButton(ns("save"), "Save"))
    ))
    running <<- FALSE
    finished(FALSE)
    enableEnfaceRunElements()
    disableElements(c("pause", "stop"))
    # signal to the patient that the test has finished by changing the fixation target
    signalEndOfTest(appParams$machine)
    msgtxt <- setBackground(appParams$machine, input$xfix, 0, input$target, input$tracking)
  }) %>% bindEvent(finished(), ignoreInit = TRUE)
  # save results
  observe({
    showModal(modalDialog(title = "Saving results", "Please wait", footer = NULL))
    saveResults(input$comments)
    newReports(TRUE)
    msg("Test finished. Results succesfully saved")
    removeModal()
  }) %>% bindEvent(input$save, ignoreInit = TRUE)
  ##################
  # Control routines
  ##################
  # run search step
  runStep <- function(type)
    ShinySender$push(title = "opiStatement", message = "opiEnfaceStepRun")
  # get results from the trial and return if done
  getTrialResults <- function() {
    resTrial(readResults())
    if(!is.null(resTrial()) && alg()$stage == TYPE[2] && allDoneEnface(alg()$locs[alg()$locs$stage == TYPE[2],])) {
      newReports(TRUE)
      return(TRUE)
    } else if(!is.null(resTrial()) && allDoneEnface(alg()$locs)) return(TRUE)
    return(FALSE)
  }
  # read results
  readResults <- function() {
    resReceived <- NULL
    # update times
    tt <<- tt + as.numeric(difftime(Sys.time(), tt0, units = "secs"))
    tt0 <<- Sys.time()
    # check if all good
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      while(ShinyReceiver$empty()) Sys.sleep(0.1)
      received <- strsplit(ShinyReceiver$pop()$message, split = " ")[[1]]
      if(length(received) == 11)
        resReceived <- parseResultsEnface(received, tt, tp)
      else
        msg(errortxt("Wrong number of parameters received"))
      if(!is.null(resReceived)) {
        updateLocations(resReceived)
        aa <- alg()
        aa$res <- rbind(aa$res, resReceived)
        alg(aa)
      }
    } else msg(errortxt(msgtxt$message))
    return(resReceived)
  }
  ##########
  # Routines
  ##########
  checkInput <- function() {
    if(is.na(input$nreps) || is.na(input$position) || is.na(input$offset) ||
       is.na(input$npts) || is.na(input$ddb) || is.na(input$resolution) ||
       is.na(input$extent) || is.na(input$size) || is.na(input$rmin) || is.na(input$rmax) ||
       is.na(input$xmin) || is.na(input$xmax) || is.na(input$ymin) || is.na(input$ymax))
      return(FALSE)
    isolate({
      if(input$nreps < 1) updateNumericInput(session = session, "nreps", value = 1)
      if(input$nreps > 5) updateNumericInput(session = session, "nreps", value = 5)
      if(input$offset < 0) updateNumericInput(session = session, "offset", value = 0)
      if(input$offset > 3) updateNumericInput(session = session, "offset", value = 3)
      if(input$npts < 1) updateNumericInput(session = session, "npts", value = 1)
      if(input$npts > 20) updateNumericInput(session = session, "npts", value = 20)
      if(input$resolution < 0.2) updateNumericInput(session = session, "resolution", value = 0.2)
      if(input$extent < 0) updateNumericInput(session = session, "extent", value = 0)
      if(input$rmin < 1) updateNumericInput(session = session, "rmin", value = 1)
      if(input$rmax < input$rmin + 4) updateNumericInput(session = session, "rmax", value = input$rmin + 4)
      if(input$xmin > 0) updateNumericInput(session = session, "xmin", value = 0)
      if(input$xmax < 0) updateNumericInput(session = session, "xmax", value = 0)
      if(input$ymin > 0) updateNumericInput(session = session, "ymin", value = 0)
      if(input$ymax < 0) updateNumericInput(session = session, "ymax", value = 0)
    })
    return(TRUE)
  }
  fillPars <- function() {
    alg(initAlgorithmEnface(runParams(), patient()$age, fnames[input$fileTable_rows_selected], input$nreps, input$position,
                            input$offset, input$npts, input$ddb, input$resolution, input$extent, input$size,
                            input$rmin, input$rmax, input$xmin, input$xmax, input$ymin, input$ymax))
    pars <- runParams()
    pars$eye <- alg()$enfaceEye ### NEEDS CHECKING!!!
    runParams(pars)
    if(is.null(alg())) {
      disableElements("enface")
      errorMessage("No test regions found")
    } else if(opiInitialized()) enableElements("enface")
  }
  initRunVariables <- function() {
    resTrial(NA) # to force refresh
    resTrial(NULL)
    state <<- "run"
    systime <<- Sys.time()
    finished(FALSE)
    # reset time counters
    tp0 <<- tt <<- tp <<- 0
    tt0 <<- Sys.time()
    aa <- alg()
    aa$res <- data.frame()
    alg(aa)
  }
  updateLocations <- function(resReceived) {
    aa <- alg()
    x <- resReceived$x
    y <- resReceived$y
    if(runParams()$eye == "L") x <- -x
    idx <- which(aa$locs$x == x & aa$locs$y == y)
    if(length(idx) == 0) warning("error: rounding problem")
    aa$locs$level[idx] <- resReceived$level
    aa$locs$th[idx] <- resReceived$th
    aa$locs$seen[idx] <- resReceived$seen
    aa$locs$done[idx] <- resReceived$done
    alg(aa)
  }
  nasalStage <- function() {
    stage <- "nas"
    aa <- alg()
    # select locations inside the projected scotoma
    idx <- which(aa$locs$stage == stage)
    if(length(idx) == 0 ) return(FALSE) # if no new locations, then return no new stage
    # if new test locations, then send them to server
    statement <- paste("opiEnfaceOpenNewLocs")
    ShinySender$push(title = "opiStatement", message = statement)
    sendNewLocsEnface(idx)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      aa$stage <- stage
      alg(aa)
      msg(paste("Stage ", stage, " for enface perimetry started for eye", runParams()$eye))
      return(TRUE)
    } else msg(errortxt(msgtxt$message))
  }
  saveResults <- function(comments, savepdf = TRUE) {
    tdate <- format(systime, "%Y-%m-%d")
    ttime <- format(systime, "%H:%M:%S")
    # if patient folder does not exist, then create
    dir.create("results/", showWarnings = FALSE) # create directories if they do not exist
    dir.create(paste0("results/logs/"), showWarnings = FALSE)
    fid <- paste(as.character(patient()$id), "enface", sep = "_")
    # save log first
    fnamelog <- paste0("results/logs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamelocs <- paste0("results/logs/", fid, "_locs", format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamePdf <- paste0("results/pdfs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".pdf")
    fname <- paste0("results/", fid, ".csv")
    datsave <- dat <- prepareToSaveEnface(patient(), alg(), appParams, runParams(), input$tracking, tdate, ttime, comments)
    # if file exist, append result
    if(file.exists(fname)) {
      datsave <- read.csv(file = fname, colClasses = "character")
      if(tail(datsave$id, 1) == dat$id && tail(datsave$eye, 1) == dat$eye &&
         tail(datsave$date, 1) == tdate && tail(datsave$time, 1) == ttime)
        datsave[nrow(datsave), 14:ncol(datsave)] <- dat[1, 14:ncol(datsave)]
      else datsave <- rbind(datsave, dat)
    }
    # save test results for the patient and generate pdf
    write.csv(alg()$res, file = fnamelog, row.names = FALSE)
    locs <- alg()$locs[, c("x", "y", "region", "type", "segment", "stage", "size", "th", "level")]
    if(alg()$stage == TYPE[2]) locs <- locs[locs$stage == TYPE[2],]
    write.csv(locs, file = fnamelocs, row.names = FALSE)
    write.csv(datsave, file = fname, row.names = FALSE)
    if(savepdf) savePDF(fnamePdf, dat, alg()$locs, alg()$res)
  }
}