sapUI <- function(id) {
  ns <- NS(id)
  gridNames <- c("select", names(grids))
  names(gridNames) <- c("Select grid", unname(sapply(grids, function(gg) return(gg$name))))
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
          column(4, selectInput(ns("grid"), "Grid", choices = gridNames, selected = "select")),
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
      column(4, htmlOutput(ns("textres")))
    )
  )
}

sap <- function(input, output, session) {
  ns <- session$ns
  # parameters for OPI
  opiParams <- NULL
  # results
  msg <- reactiveVal("Press Start OPI")
  resTrial <- reactiveVal(NULL)
  running <- FALSE
  finished <- reactiveVal(FALSE)
  state <- NA
  runType <- NULL
  trialType <- NULL
  lastTrialType <- NULL
  foveadb <- reactiveVal(NA)
  res <- NULL
  locs <- reactiveVal(NULL)
  # define routine to initialized all run control variables
  tp0 <- tt <- tp <- tt0 <- NULL
  #########
  # Outputs
  #########
  output$patient <- renderUI(parsePatientOutput(patient()))
  output$initInfo <- renderUI(parseRunParams(runParams()))
  output$msgconn <- renderText(msg())
  output$plotres <- renderPlot(plotSap(resTrial(), locs(), runParams(), foveadb()))
  output$textres <- renderUI(renderResultsSap(resTrial(), res, nrow(locs())))
  ##############
  # main control
  ##############
  # schedule running a trial step or receiving its results
  observe({
    invalidateLater(100)
    req(running)
    if(state == "run") { # run trial
      trialType <<- checkTrialType()
      runStep()
      lastTrialType <<- trialType
      state <<- "read"
    } else { # read results
      getTrialResults()
      state <<- "run"
    }
  })
  # pause test halfway through
  observe({
    running <<- !running
    if(running) {
      if(runType != "F") tp <<- tp + as.numeric(difftime(Sys.time(), tp0, units = "secs"))
      updateActionButton(session, "pause", label = "Pause")
      msg("Continuing test ...")
    } else {
      if(runType != "F") tp0 <<- Sys.time()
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
    if(opiInitialized() && input$grid != "select")
      enableElements(c("fovea", "run"))
    else
      disableElements(c("fovea", "run"))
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
    source("modules/sapServer.r", local = TRUE)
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
      initRunVariables("A")
      opiInitialized(TRUE)
      disableElements(c("machine", "init"))
      enableElements("close")
      if(input$grid != "select") enableElements(c("fovea", "run"))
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
    msgtxt <- setBackground(appParams$machine, 0, 0, 1, input$tracking)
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
    statement <- paste("opiTestInit", runParams()$eye, input$algorithm, "fovea")
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableRunElements()
      enableElements(c("pause", "stop"))
      msg(paste("Running", input$algorithm, "algorithm at the fovea for eye", runParams()$eye))
      runType <<- "F"
      initRunVariables(runType)
      running <<- TRUE
    } else {
      msg(errortxt(msgtxt$message))
      msgtxt <- setBackground(appParams$machine, input$xfix, 0, input$target, input$tracking)
    }
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$foveaOK, ignoreInit = TRUE)
  observe({
    msgtxt <- setBackground(appParams$machine, input$xfix, 0, input$target, input$tracking)
    if(msgtxt$title != "OK") {
      msg(errortxt(msgtxt$message))
    }
    msg("Test in fovea cancelled")
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$foveaCancel, ignoreInit = TRUE)
  # start test
  observe({
    msgtxt <- setBackground(appParams$machine, input$xfix, 0, input$target, input$tracking)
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
    statement <- paste("opiTestInit", runParams()$eye,
                       input$algorithm, input$grid)
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableRunElements()
      enableElements(c("pause", "stop"))
      msg(paste("Running", input$algorithm, "algorithm for eye", runParams()$eye))
      runType <<- "N"
      initRunVariables(runType)
      running <<- TRUE
    } else msg(errortxt(msgtxt$message))
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$runOK, ignoreInit = TRUE)
  # When test finishes
  observe({
    req(finished())
    if(state == "read") { # read results
      getTrialResults()
      state <<- "run"
    }
    msg("Finished")
    running <<- FALSE
    finished(FALSE)
    # If the test has been completed, not only tested at the fovea, then save results
    if(any(res$type == "N")) {
      showModal(modalDialog(
        textInput(ns("comments"), "Comments", value = input$comments),
        title = "The test finished successfully", "Press save to continue",
        footer = tagList(actionButton(ns("save"), "Save"))
      ))
    }
    enableRunElements()
    disableElements(c("pause", "stop"))
    # signal to the patient that the test has finished by changing the fixation target
    signalEndOfTest(appParams$machine)
    msgtxt <- setBackground(appParams$machine, input$xfix, 0, input$target, input$tracking)
  }) %>% bindEvent(finished(), ignoreInit = TRUE)
  # save results
  observe({
    saveResults()
    newReports(TRUE)
    msg("Results have been saved")
    removeModal()
  }) %>% bindEvent(input$save, ignoreInit = TRUE)
  ##################
  # Control routines
  ##################
  # return the type of trial
  checkTrialType <- function() {
    if(runType == "F") return("F") # fovea trial step
    if(sum(res$type == "N") == 0) return("N") # first step is a normal trial
    fp <- substr(lastTrialType, 1, 1) != "F" && sum(res$type == "N") %% appParams$fprate == 0
    fn <- substr(lastTrialType, 1, 1) != "F" && sum(res$type == "N") %% appParams$fnrate == 0
    if(!fp && !fn) return("N") # if not, then normal step
    # FP has priority over FN
    if(fp) return("FP")
    if(fn) return("FN")
  }
  # run trial step
  runStep <- function() {
    if(trialType == "F" || trialType == "N") {
      ShinySender$push(title = "opiStatement", message = "opiTestStepRun")
    }
    if(trialType == "FP") {
      pars <- falsePositivePars(locs(), runParams()$eye)
      statement <- paste("opiTestCatchTrial", pars$loc, pars$x, pars$y, pars$db)
      ShinySender$push(title = "opiStatement", message = statement)
    }
    if(trialType == "FN") {
      pars <- falseNegativePars(locs(), res, runParams()$eye)
      if(!is.null(pars)) {
        statement <- paste("opiTestCatchTrial", pars$loc, pars$x, pars$y, pars$db)
        ShinySender$push(title = "opiStatement", message = statement)
      } # no suitable locations for FN catch trial. Moving on.
    }
  }
  # get results from the trial and return if done
  getTrialResults <- function() {
    readResults()
    if(!is.null(resTrial())) {
      if(trialType == "F" && resTrial()$done) {
        finished(TRUE)
        running <<- FALSE
      }
      if(trialType == "N" && all(locs()$done)) {
        finished(TRUE)
        running <<- FALSE
      }
    }
  }
  # read results
  readResults <- function() {
    resReceived <- NULL
    # update times
    if(runType != "F") {
      tt <<- tt + as.numeric(difftime(Sys.time(), tt0, units = "secs"))
      tt0 <<- Sys.time()
    }
    # check if all good
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      while(ShinyReceiver$empty()) Sys.sleep(0.1)
      received <- strsplit(ShinyReceiver$pop()$message, split = " ")[[1]]
      if(length(received) == 12)
          resReceived <- parseResultsSap(received, trialType, tt, tp)
      else msg(errortxt("Wrong number of parameters received"))
      if(!is.null(resReceived)) {
        res <<- rbind(res, resReceived)
        if(trialType == "F") # update results
          foveadb(resReceived$th)
        else if(trialType == "N")
          updateLocations(resReceived)
      }
    } else if(msgtxt$title != "FN") msg(errortxt(msgtxt$message))
    resTrial(resReceived)
  }
  ##########
  # Routines
  ##########
  initRunVariables <- function(type) {
    resTrial(NA) # to force refresh
    resTrial(NULL)
    state <<- "run"
    finished(FALSE)
    # reset time counters
    if(type != "F") {
      tp0 <<- tt <<- tp <<- 0
      tt0 <<- Sys.time()
    }
    if(type == "A" || type == "F") {
      # remove all results at the fovea
      res <<- res[res$type != "F",]
    }
    if(type == "A" || type == "N") {
      if(input$grid != "select") {
        ll <- grids[[input$grid]]$locs
        if(!is.na(runParams()$eye) & runParams()$eye == "L") ll$x <- -ll$x
        ll$th <- NA
        ll$done <- FALSE
        locs(ll)
        # remove all results but those at the fovea
        res <<- res[res$type == "F",]
      } else locs(NULL)
    }
  }
  updateLocations <- function(resReceived) {
    ll <- locs()
    ll$th[resReceived$loc] <- resReceived$th
    ll$done[resReceived$loc] <- resReceived$done
    locs(ll)
  }
  saveResults <- function() {
    systime  <- Sys.time()
    tdate    <- format(systime, "%Y-%m-%d")
    ttime    <- format(systime, "%H:%M:%S")
    # if patient folder does not exist, then create
    dir.create("results/", showWarnings = FALSE) # create directories if they do not exist
    dir.create(paste0("results/logs/"), showWarnings = FALSE)
    fid <- paste(as.character(patient()$id), "sap", sep = "_")
    # save log first
    fnamelog <- paste0("results/logs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamelocs <- paste0("results/logs/", fid, "_locs", format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamePdf <- paste0("results/pdfs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".pdf")
    fname <- paste0("results/", fid, ".csv")
    datsave <- dat <- prepareToSaveSap(patient(), appParams, input$algorithm, input$grid, runParams(),
                                       input$tracking, tdate, ttime, input$comments, res, foveadb())
    # if file exist, append result
    if(file.exists(fname)) datsave <- rbind(read.csv(file = fname, colClasses = "character"), datsave)
    # save test results for the patient and generate pdf
    write.csv(res, file = fnamelog, row.names = FALSE)
    locs <- locs()[,c("x", "y", "w", "th")]
    if(dat$eye == "L") locs$x <- -locs$x
    write.csv(locs, file = fnamelocs, row.names = FALSE)
    write.csv(datsave, file = fname, row.names = FALSE)
    savePDF(fnamePdf, dat, locs, res)
  }
}