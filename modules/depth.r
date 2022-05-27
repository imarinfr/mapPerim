depthUI <- function(id) {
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
               column(4, numericInput(ns("radius1"), "Radius 1", value = 6)),
               column(4, numericInput(ns("radius2"), "Radius 2", value = 8)),
               column(4, numericInput(ns("radius3"), "Radius 3", value = 10))
             ),
             fluidRow(
               column(4, numericInput(ns("sep1"), "Sep", value = 1.5)),
               column(4, numericInput(ns("sep2"), "Sep", value = 2)),
               column(4, numericInput(ns("sep3"), "Sep", value = 2.5))
             ),
             fluidRow(
               column(4, numericInput(ns("size1"), "Size", value = 0.43)),
               column(4, numericInput(ns("size2"), "Size", value = 0.43)),
               column(4, numericInput(ns("size3"), "Size", value = 0.43))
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
             actionButton(ns("height"), label = "Height", width = "45%", disabled = TRUE),
             actionButton(ns("circle"), label = "Circle", width = "45%", disabled = TRUE)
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
             column(8, align = "center", disabled(actionButton(ns("TODO"), label = "TODO", width = "30%"))),
    )
  )
}

depth <- function(input, output, session) {
  ns <- session$ns
  msg <- reactiveVal("Press Start OPI")
  resTrial <- reactiveVal(NULL)
  runParams <- reactiveVal(list(eye = NA, bs = NA, prl = NA, onh = NA))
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
  output$initInfo <- renderUI(parseRunParams(runParams()))
  output$msgconn <- renderText(msg())
  output$plotres <- renderPlot(circlePlot(res(), patient(), runParams()$eye))
  output$textres <- renderUI(renderCircleResult(resTrial(), res()))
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
    enableCircleRunElements()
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
    source("modules/depthServer.r", local = TRUE)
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
      enableElements(c("close", "height", "circle"))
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
    disableElements(c("close", "height", "circle"))
    enableElements("init")
    ShinySender$push(title = "CMD", message = "opiClose")
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msg(ShinyReceiver$pop()$message)
    opiInitialized(FALSE)
    ShinySender$reset()
    ShinyReceiver$reset()
  }) %>% bindEvent(input$close, ignoreInit = TRUE)
  # start algorithm to obtain the height
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title == "OK") {
      showModal(modalDialog(
        title = paste("Start the algorithm to estimate the height in eye", runParams()$eye),
        "Press 'Yes' when ready or 'Cancel'",
        footer = tagList(actionButton(ns("heightOK"), "Start"),
                         actionButton(ns("heightCancel"), "Cancel"))
      ))
    } else {
      msg(errortxt(msgtxt$message))
      removeModal()
    }
  }) %>% bindEvent(input$height, ignoreInit = TRUE)
  # if OK to obtain the height
  observe({
    statement <- paste("opiHeightInit", runParams()$eye, input$db)
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableCircleRunElements()
      enableElements(c("pause", "stop"))
      msg(paste("Running height estimation algorithm for eye", runParams()$eye))
      runType <<- "H"
      initRunVariables()
      running <<- TRUE
    } else msg(errortxt(msgtxt$message))
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$heightOK, ignoreInit = TRUE)
  # cancel circle perimetry
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title != "OK") {
      msg(errortxt(msgtxt$message))
    }
    msg("Height estimation cancelled")
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$heightCancel, ignoreInit = TRUE)
  # start circle perimetry
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title == "OK") {
      showModal(modalDialog(
        title = paste("Start circle perimetry for eye", runParams()$eye),
        "Press 'Yes' when ready or 'Cancel'",
        footer = tagList(actionButton(ns("circleOK"), "Start"),
                         actionButton(ns("circleCancel"), "Cancel"))
      ))
    } else {
      msg(errortxt(msgtxt$message))
      removeModal()
    }
  }) %>% bindEvent(input$circle, ignoreInit = TRUE)
  # if OK to test blind spot location
  observe({
    statement <- paste("opiCircleInit", runParams()$eye, input$db)
    ShinySender$push(title = "opiStatement", message = statement)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableCircleRunElements()
      enableElements(c("pause", "stop"))
      msg(paste("Running circle perimetry for eye", runParams()$eye))
      runType <<- "C"
      initRunVariables()
      running <<- TRUE
    } else msg(errortxt(msgtxt$message))
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$circleOK, ignoreInit = TRUE)
  # cancel circle perimetry
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title != "OK") {
      msg(errortxt(msgtxt$message))
    }
    msg("Circle perimetry cancelled")
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$circleCancel, ignoreInit = TRUE)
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
    enableCircleRunElements()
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
    if(type == "H")
      ShinySender$push(title = "opiStatement", message = "opiHeightStepRun")
    if(type == "C")
      ShinySender$push(title = "opiStatement", message = "opiCircleStepRun")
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
        resReceived <- parseCircleResults(received, tt, tp)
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