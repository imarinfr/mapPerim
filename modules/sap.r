sapUI <- function(id) {
  ns <- NS(id)
  gridNames <- names(grids)
  names(gridNames) <- unname(sapply(grids, function(gg) return(gg$name)))
  algorithms <- list("ZEST" = "ZEST", "Full Threshold" = "FT", "Staircase 4-2" = "staircase")
  targets <- list("Point" = 0, "Square" = 1)
  tagList(
    fluidRow(
      column(4,
        htmlOutput(ns("patient")),
        htmlOutput(ns("initInfo"))
      ),
      column(8,
        fluidRow(
          column(4, selectInput(ns("grid"), "Grid", choices = gridNames, selected = gridNames[1])),
          column(5, selectInput(ns("algorithm"), "Algorithm", choices = algorithms, selected = "ZEST"))
        ),
        fluidRow(
          column(4, selectInput(ns("xfix"), "Fixation point", choices = c(-20, -6, -3, 0, 3, 6, 20), selected = 0)),
          column(4, selectInput(ns("target"), "Fixation target", choices = targets, selected = 0)),
          column(4, radioButtons(ns("tracking"), "Tracking", choices = c("On", "Off"), selected = "On", inline = TRUE))
        )
      )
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
        actionButton(ns("fovea"), label = "Test fovea", width = "45%", disabled = TRUE),
        actionButton(ns("run"), label = "Start test", width = "45%", disabled = TRUE)
      ),
      column(2, actionButton(ns("close"), label = "Close OPI", width = "100%",  disabled = TRUE)),
      column(4, align = "center",
        actionButton(ns("pause"), label = "Pause", width = "45%",  disabled = TRUE),
        actionButton(ns("stop"), label = "Stop", width = "45%",  disabled = TRUE)
      )
    ),
    fluidRow(br(),
      column(8, plotOutput(ns("plotres"))),
      column(4,
        htmlOutput(ns("textres")),
        textInput(ns("comments"), label = "Comments", width = "100%")
      )
    ),
    fluidRow(
      column(4, disabled(actionButton(ns("save"), label = "Save", width = "100%"))),
      column(4, disabled(actionButton(ns("cancel"), label = "Cancel", width = "100%")))
    )
  )
}

sap <- function(input, output, session) {
  ns <- session$ns
  # parameters for OPI
  opiParams <- NULL
  # results
  msg <- reactiveVal("Press Start OPI to start testing")
  resTrial <- reactiveVal(NULL)
  runParams <- reactiveVal(list(eye = NA, prl = NA, onh = NA))
  running <- FALSE
  state <- NA
  runType <- NULL
  trialType <- NULL
  lastTrialType <- NULL
  foveadb <- NULL
  res <- NULL
  locs <- NULL
  # define routine to initialized all run control variables
  tp0 <- tt <- tp <- tt0 <- NULL
  #########
  # Outputs
  #########
  output$patient <- renderUI(parsePatientOutput(patient()))
  output$initInfo <- renderUI(parseRunParams(runParams()))
  output$msgconn <- renderText(msg())
  output$plotres <- renderPlot(resPlot(resTrial(), locs, runParams()$eye, foveadb, patient()))
  output$textres <- renderUI(renderResult(resTrial(), res, nrow(locs)))
  ##############
  # main control
  ##############
  # schedule running a trial step or receiving its results
  observe({
    invalidateLater(100)
    req(running)
    if(state == "run") { # run trial
      trialType <<- checkTrialType()
      success <- runStep(trialType)
      lastTrialType <<- trialType
      state <<- "read"
    } else if(state == "read") { # read results
      getTrialResults(trialType)
      state <<- "run"
    }
  })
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
      getTrialResults(trialType)
      state <<- "run"
    }
    msg(errortxt("Test run stopped"))
    enableRunElements()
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
  # if grid changes delete grid results
  observe({
    initRunVariables("A")
  }) %>% bindEvent(input$grid)
  # if fixation point changes, update target as required
  observe({
    if(abs(as.numeric(input$xfix)) > 3 & input$target == 1) {
      showModal(modalDialog(title = "Fixation target",
                            "For fixation locations > 3 degrees, target must be Point",
                            easyClose = TRUE))
      updateSelectInput(session, "target", selected = 0)
    }
  }) %>% bindEvent(input$xfix, ignoreInit = TRUE)
  # if target changes update input parameters
  observe({
    if(abs(as.numeric(input$xfix)) > 3 & input$target == 1) {
      showModal(modalDialog(title = "Fixation target",
                            "For fixation locations > 3 degrees, target must be Point",
                            easyClose = TRUE))
      updateSelectInput(session, "target", selected = 0)
    }
  }) %>% bindEvent(input$target, ignoreInit = TRUE)
  # initialize OPI
  observe({
    # Initialize OPI server
    showModal(modalDialog(title = "OPI connection", "Initializing OPI", footer = NULL))
    ShinySender$reset()
    ShinyReceiver$reset()
    # initialize server
    source("modules/server.r", local = TRUE)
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
        runParams(parseInitResults(received))
      else msg(errortxt("Wrong number of parameters received"))
      initRunVariables("A")
      opiInitialized(TRUE)
      disableElements(c("machine", "init"))
      enableElements(c("fovea", "close", "run"))
      msg(msgtxt$message)
    } else {
      ShinySender$push(title = "CMD", message = "opiClose")
      while(ShinyReceiver$empty()) Sys.sleep(0.1)
      opiInitialized(FALSE)
      enableElements(c("machine", "init"))
      msg(errortxt(msgtxt$message))
    }
    removeModal()
    Sys.sleep(0.25)
  }) %>% bindEvent(input$init, ignoreInit = TRUE)
  # close OPI connection
  observe({
    disableElements(c("close", "fovea", "run"))
    enableElements(c("machine", "init"))
    ShinySender$push(title = "CMD", message = "opiClose")
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msg(ShinyReceiver$pop()$message)
    opiInitialized(FALSE)
    ShinySender$reset()
    ShinyReceiver$reset()
  }) %>% bindEvent(input$close, ignoreInit = TRUE)
  # test fovea
  observe({
    if(appParams$machine == "Compass")
      statement <- paste("opiSetBackground 0 1", input$tracking)
    else
      statement <- "opiSetBackground"
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      showModal(modalDialog(
        title = "Start testing the fovea",
        "Press 'Yes' when ready or 'Cancel'",
        footer = tagList(actionButton(ns("foveaOK"), "Start"),
                         actionButton(ns("foveaCancel"), "Cancel"))
      ))
    } else {
      removeModal()
      msg(errortxt(msgtxt$message))
    }
  }) %>% bindEvent(input$fovea, ignoreInit = TRUE)
  # if OK to test fovea
  observe({
    statement <- paste("opiTestInit", input$algorithm, "fovea")
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableRunElements()
      enableElements(c("pause", "stop"))
      msg("Running luminance perimetry at the fovea")
      runType <<- "F"
      initRunVariables(runType)
      running <<- TRUE
    } else {
      msg(errortxt(msgtxt$message))
      if(appParams$machine == "Compass")
        statement <- paste("opiSetBackground", input$xfix, input$target, input$tracking)
      else
        statement <- "opiSetBackground"
      ShinySender$push(title = "opiStatement", message = statement)
      while(ShinyReceiver$empty()) Sys.sleep(0.1)
      msgtxt <- ShinyReceiver$pop()
    }
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$foveaOK, ignoreInit = TRUE)
  observe({
    if(appParams$machine == "Compass")
      statement <- paste("opiSetBackground", input$xfix, input$target, input$tracking)
    else
      statement <- "opiSetBackground"
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title != "OK") {
      msg(errortxt(msgtxt$message))
    }
    msg("Test in fovea cancelled")
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$foveaCancel, ignoreInit = TRUE)
  # start test
  observe({
    if(appParams$machine == "Compass")
      statement <- paste("opiSetBackground", input$xfix, input$target, input$tracking)
    else
      statement <- "opiSetBackground"
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      showModal(modalDialog(
        title = paste("Start the", input$algorithm, "perimetry for eye", runParams()$eye),
        "Press 'Yes' when ready or 'Cancel'",
        footer = tagList(actionButton(ns("runOK"), "Start"), modalButton("Cancel"))
      ))
    } else {
      msg(errortxt(msgtxt$message))
      removeModal()
    }
  }) %>% bindEvent(input$run, ignoreInit = TRUE)
  # if OK to run test in selected grid
  observe({
    statement <- paste("opiTestInit", input$algorithm, input$grid)
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableRunElements()
      enableElements(c("pause", "stop"))
      msg(paste("Running", input$algorithm, "perimetry for eye", runParams()$eye))
      runType <<- "N"
      initRunVariables(runType)
      running <<- TRUE
    } else msg(errortxt(msgtxt$message))
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$runOK, ignoreInit = TRUE)
  # save test once finished
  observe({ # save and allow to run a fresh test
    saveResults()
    updateTextInput(session, "comments", value = "")
    disableElements(c("save", "cancel"))
    enableRunElements()
    msg("Results have been saved")
    newReports(TRUE)
  }) %>% bindEvent(input$save, ignoreInit = TRUE)
  # cancel save once the test has finished
  observe({ # do not save and allow to run a fresh test
    updateTextInput(session, "comments", value = "")
    disableElements(c("save", "cancel"))
    enableRunElements()
    msg(errortxt("Results have not been saved"))
  }) %>% bindEvent(input$cancel, ignoreInit = TRUE)
  ##################
  # Control routines
  ##################
  # return the type of trial to
  checkTrialType <- function() {
    if(runType == "F") return("F") # fovea trial step
    if(sum(res$type == "N") == 0) return("N") # first step is a normal trial
    fp <- lastTrialType != "FP" && sum(res$type == "N") %% appParams$fprate == 0
    fn <- lastTrialType != "FN" && sum(res$type == "N") %% appParams$fnrate == 0
    if(!fp && !fn) return("N") # if not, then normal step
    # FP has priority over FN
    if(fp) return("FP")
    if(fn) return("FN")
  }
  # run trial step
  runStep <- function(type) {
    if(type == "F" || type == "N") {
      ShinySender$push(title = "opiStatement", message = "opiTestStepRun")
    }
    if(type == "FP") {
      pars <- falsePositivePars(locs, runParams()$eye)
      statement <- paste("opiTestCatchTrial", pars$loc, pars$x, pars$y, pars$db)
      ShinySender$push(title = "opiStatement", message = statement)
    }
    if(type == "FN") {
      pars <- falseNegativePars(locs, res, runParams()$eye)
      if(!is.null(pars)) {
        statement <- paste("opiTestCatchTrial", pars$loc, pars$x, pars$y, pars$db)
        ShinySender$push(title = "opiStatement", message = statement)
      } else ShinyReceiver$push("FN", "No suitable locations for FN catch trial. Moving on")
    }
  }
  # get results from the trial and return if done
  getTrialResults <- function(type) {
    done <- FALSE
    resTrial(readResults(type))
    if(!is.null(resTrial())) {
      if(type == "F") done <- resTrial()$done
      if(type == "N") done <- all(locs$done)
      if(done) finish()
    }
  }
  # read results
  readResults <- function(type) {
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
      if(length(received) == 12)
        resReceived <- parseResults(received, type)
      else msg(errortxt("Wrong number of parameters received"))
      if(!is.null(resReceived)) {
        res <<- rbind(res, resReceived)
        if(type == "F") # update results
          foveadb <<- resReceived$th
        else if(type == "N")
          updateLocations(resReceived)
      }
    } else if(msgtxt$title != "FN") msg(errortxt(msgtxt$message))
    return(resReceived)
  }
  # check if finished
  finish <- function() {
    resTrial(NULL)
    running <<- FALSE
    state <<- "run"
    if(runType == "F")
      msg("Test finished at fovea")
    else
      msg("Test finished")
    enableElements(c("fovea", "run"))
    disableElements(c("pause", "stop"))
    if(sum(res$type == "N") > 0) enableElements(c("save", "cancel"))
  }
  ##########
  # Routines
  ##########
  initRunVariables <- function(type) {
    resTrial(NA) # to force refresh
    resTrial(NULL)
    state <<- "run"
    # reset time counters
    tp0 <<- tt <<- tp <<- 0
    tt0 <<- Sys.time()
    if(type == "A" || type == "F") {
      foveadb <<- NULL
      # remove all results at the fovea
      res <<- res[res$type != "F",]
    }
    if(type == "A" || type == "N") {
      locs <<- grids[[input$grid]]$locs
      if(!is.na(runParams()$eye) & runParams()$eye == "L") locs$x <<- -locs$x
      locs$th <<- NA
      locs$done <<- FALSE
      # remove all results but those at the fovea
      res <<- res[res$type == "F",]
    }
  }
  parseInitResults <- function(received) {
    prl <- data.frame(x = as.numeric(received[1]), y = as.numeric(received[2]))
    onh <- data.frame(x = as.numeric(received[3]), y = as.numeric(received[4]))
    eye <- ifelse(onh$x >= 0, "R", "L")
    if(eye == "L") {
      prl$x <- -prl$x
      onh$x <- -onh$x
    }
    return(list(eye = eye, prl = prl, onh = onh))
  }
  parseResults <- function(received, type) {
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
  updateLocations <- function(resReceived) {
    locs$th[resReceived$loc] <<- resReceived$th
    locs$done[resReceived$loc] <<- resReceived$done
  }
  saveResults <- function() {
    systime  <- Sys.time()
    tdate    <- format(systime, "%Y-%m-%d")
    ttime    <- format(systime, "%H:%M:%S")
    # if patient folder does not exist, then create
    dir.create("results/", showWarnings = FALSE) # create directories if they do not exist
    dir.create(paste0("results/logs/"), showWarnings = FALSE)
    fid <- paste(as.character(patient()$id), input$grid, sep = "_")
    # save log first
    fnamelog <- paste0("results/logs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamelocs <- paste0("results/logs/", fid, "_locs", format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    write.csv(res, file = fnamelog, row.names = FALSE)
    write.csv(locs[,c("x", "y", "w", "th")], file = fnamelocs, row.names = FALSE)
    # then save the processed test
    fname <- paste0("results/", fid, ".csv")
    dat <- prepareToSave(patient(), appParams, input$algorithm, input$grid, runParams(),
                         input$tracking, tdate, ttime, input$comments, res, foveadb, locs)
    # if file exist, append result
    if(file.exists(fname)) dat <- rbind(read.csv(file = fname, colClasses = "character"), dat)
    # save test for the patient
    write.csv(dat, file = fname, row.names = FALSE)
  }
}