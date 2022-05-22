bsUI <- function(id) {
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
      column(3,
        fluidRow(
          column(8, numericInput(ns("db"), "dB level", value = 17))
        ),
        fluidRow(
          column(10, selectInput(ns("target"), "Fixation target", choices = targets, selected = 0))
        ),
        fluidRow(
          column(10, radioButtons(ns("tracking"), "Tracking", choices = c("On", "Off"), selected = "On", inline = TRUE))
        )
      ),
      column(5,
        fluidRow(
          column(4, numericInput(ns("xstep1"), "X step 1", value = 6)),
          column(4, numericInput(ns("ystep1"), "y step 1", value = -3)),
          column(4, numericInput(ns("ystep2"), "y step 2", value = -18))
        ),
        fluidRow(
          column(6, numericInput(ns("xbig"), "x large step", value = 2)),
          column(6, numericInput(ns("xsmall"), "x small step", value = 1))
        ),
        fluidRow(
          column(6, numericInput(ns("ybig"), "y large step", value = 3)),
          column(6, numericInput(ns("ysmall"), "y small step", value = 1))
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
        actionButton(ns("search"), label = "Search", width = "45%", disabled = TRUE),
        actionButton(ns("test"), label = "Test", width = "45%", disabled = TRUE)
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
    ),
    fluidRow(br(),
      column(8, align = "center", disabled(actionButton(ns("update"), label = "Update blind spot", width = "30%"))),
    )
  )
}

bs <- function(input, output, session) {
  ns <- session$ns
  msg <- reactiveVal("Press Start OPI")
  resTrial <- reactiveVal(NULL)
  searchParams <- reactiveVal(list(eye = NA, prl = NA, onh = NA))
  running <- FALSE
  finished <- reactiveVal(FALSE)
  state <- NA
  runType <- NULL
  res <- reactiveVal(NULL)
  # define routine to initialized all run control variables
  tp0 <- tt <- tp <- tt0 <- NULL
  #########
  # Outputs
  #########
  output$patient <- renderUI(parsePatientOutput(patient()))
  output$initInfo <- renderUI(parseRunParams(patient(), searchParams()))
  output$msgconn <- renderText(msg())
  output$plotres <- renderPlot(bsPlot(res(), patient(), searchParams()$eye, input$xstep1, input$ystep1))
  output$textres <- renderUI(renderBsResult(resTrial(), res()))
  ##############
  # main control
  ##############
  # schedule running a trial step or receiving its results
  observe({
    invalidateLater(100)
    req(running)
    if(state == "run") { # run trial
      runStep(runType)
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
    enableBsRunElements()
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
        searchParams(parseInitResults(received))
      else msg(errortxt("Wrong number of parameters received"))
      initRunVariables()
      opiInitialized(TRUE)
      disableElements("init")
      enableElements(c("close", "search", "test"))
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
    disableElements(c("close", "search", "test"))
    enableElements("init")
    ShinySender$push(title = "CMD", message = "opiClose")
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msg(ShinyReceiver$pop()$message)
    opiInitialized(FALSE)
    ShinySender$reset()
    ShinyReceiver$reset()
  }) %>% bindEvent(input$close, ignoreInit = TRUE)
  # start test
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title == "OK") {
      showModal(modalDialog(
        title = paste("Search for the blind spot in eye", searchParams()$eye),
        "Press 'Yes' when ready or 'Cancel'",
        footer = tagList(actionButton(ns("searchOK"), "Start"), modalButton("Cancel"))
      ))
    } else {
      msg(errortxt(msgtxt$message))
      removeModal()
    }
  }) %>% bindEvent(input$search, ignoreInit = TRUE)
  # if OK to search blind spot
  observe({
    statement <- paste("opiSearchBsInit", appParams$size, input$db, input$xstep1, input$ystep1,
                       input$ystep2, input$xbig, input$xsmall, input$ybig, input$ysmall)
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableBsRunElements()
      enableElements(c("pause", "stop"))
      msg(paste("Searching blind spot for eye", searchParams()$eye))
      runType <<- "S"
      initRunVariables()
      running <<- TRUE
    } else msg(errortxt(msgtxt$message))
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$searchOK, ignoreInit = TRUE)
  # start test blind spot position
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, 1, input$tracking)
    if(msgtxt$title == "OK") {
      showModal(modalDialog(
        fluidRow(
          column(2, numericInput(ns("bscx"), label = "Center x",
                                 value = ifelse(searchParams()$eye == "R", patient()$odbscx, patient()$osbscx))),
          column(2, numericInput(ns("bscy"), label = "Center y",
                                 value = ifelse(searchParams()$eye == "R", patient()$odbscy, patient()$osbscy))),
          column(2, numericInput(ns("dbTest"), "dB level", value = 17)),
          column(2, numericInput(ns("size"), "Size", value = appParams$size)),
          column(2, numericInput(ns("reps"), label = "Repetitions", value = 3))
        ),
        title = paste("Test the blind spot in eye", searchParams()$eye),
        "Press 'Yes' when ready or 'Cancel'",
        footer = tagList(actionButton(ns("testOK"), "Start"),
                         actionButton(ns("testCancel"), "Cancel"))
      ))
    } else {
      removeModal()
      msg(errortxt(msgtxt$message))
    }
  }) %>% bindEvent(input$test, ignoreInit = TRUE)
  # if OK to test blind spot location
  observe({
    statement <- paste("opiTestBsInit", input$size, input$dbTest, input$reps, input$bscx, input$bscy)
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableBsRunElements()
      enableElements(c("pause", "stop"))
      msg(paste0("Testing blind spot for eye ", searchParams()$eye, " at location (", input$bscx, ", ", input$bscy, ")"))
      running <<- TRUE
      runType <<- "T"
      initRunVariables()
    } else msg(errortxt(msgtxt$message))
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$testOK, ignoreInit = TRUE)
  # cancel test blind spot location
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title != "OK") {
      msg(errortxt(msgtxt$message))
    }
    msg("Test blind spot cancelled")
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$testCancel, ignoreInit = TRUE)
  # save test once finished
  observe({ # save and allow to run a fresh search
    bs <- computeBsLocation(res())
    pat <- patient()
    if(searchParams()$eye == "R") {
      pat$odbscx <- bs$x
      pat$odbscy <- bs$y
      patientTable$odbscx[which(patientTable$id == patient()$id)] <<- bs$x
      patientTable$odbscy[which(patientTable$id == patient()$id)] <<- bs$y
    } else {
      pat$osbscx <- bs$x
      pat$osbscy <- bs$y
      patientTable$osbscx[which(patientTable$id == patient()$id)] <<- bs$x
      patientTable$osbscy[which(patientTable$id == patient()$id)] <<- bs$y
    }
    patient(pat)
    save(patientTable, file = "config/patientdb.rda")
    disableElements("update")
    patientdbChanged(TRUE)
    newReports(TRUE)
    msg(paste("Blind spot location updated in patient", patient()$id))
  }) %>% bindEvent(input$update, ignoreInit = TRUE)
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
    enableBsRunElements()
    if(runType == "S") enableElements("update")
    else popupResults(res()$seen)
    disableElements(c("pause", "stop"))
    # signal to the patient that the test has finished by changing the fixation target
    signalEndOfTest(appParams$machine)
    msgtxt <- setBackground(appParams$machine, input$xfix, 0, input$target, input$tracking)
  }) %>% bindEvent(finished(), ignoreInit = TRUE)
  ##################
  # Control routines
  ##################
  # run search step
  runStep <- function(type) {
    if(type == "S")
      ShinySender$push(title = "opiStatement", message = "opiSearchBsStepRun")
    if(type == "T")
      ShinySender$push(title = "opiStatement", message = "opiTestBsStepRun")
  }
  # get results from the trial and return if done
  getTrialResults <- function() {
    resTrial(readResults())
    if(!is.null(resTrial())) {
      if(resTrial()$done) {
        running <<- FALSE
        finished(TRUE)
      }
    }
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
      if(length(received) == 9)
        resReceived <- parseBsResults(received, tt, tp)
      else
        msg(errortxt("Wrong number of parameters received"))
      if(!is.null(resReceived))
        res(rbind(res(), resReceived))
    } else  msg(errortxt(msgtxt$message))
    return(resReceived)
  }
  ##########
  # Routines
  ##########
  initRunVariables <- function() {
    resTrial(NA) # to force refresh
    resTrial(NULL)
    state <<- "run"
    finished(FALSE)
    # reset time counters
    tp0 <<- tt <<- tp <<- 0
    tt0 <<- Sys.time()
    res(NULL)
  }
}