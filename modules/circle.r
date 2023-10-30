circleUI <- function(id) {
  ns <- NS(id)
  targets <- list("Point" = 0, "Square" = 1)
  tagList(
    fluidRow(
      column(3,
        htmlOutput(ns("patient")),
        htmlOutput(ns("initInfo"))
      ),
      column(4,
        fluidRow(
         column(7, selectInput(ns("target"), "Fixation target", choices = targets, selected = 0)),
         column(5, selectInput(ns("circles"), "Number", choices = c(1, 2, 3), selected = 3))
        ),
        fluidRow(
          column(5, numericInput(ns("nreps"), "Reps", value = appParams$nreps, min = 1, max = 5)),
          column(7, radioButtons(ns("tracking"), "Tracking", choices = c("On", "Off"), selected = "On", inline = TRUE))
        ),
        fluidRow(
          column(5, numericInput(ns("ddb"), "\u0394dB", value = appParams$ddb)),
          column(5, numericInput(ns("gh"), "GH", value = isolate(runParams()$gh)))
        )
      ),
      column(5,
        fluidRow(
          column(4, numericInput(ns("radius1"), "Rad 1", value = 6)),
          column(4, numericInput(ns("radius2"), "Rad 2", value = 8)),
          column(4, numericInput(ns("radius3"), "Rad 3", value = 10))
        ),
        fluidRow(
          column(4, numericInput(ns("n1"), "Locs 1", value = 25)),
          column(4, numericInput(ns("n2"), "Locs 2", value = 25)),
          column(4, numericInput(ns("n3"), "Locs 3", value = 25))
        ),
        fluidRow(
          column(4, numericInput(ns("size1"), "Size 1", value = appParams$size)),
          column(4, numericInput(ns("size2"), "Size 2", value = appParams$size)),
          column(4, numericInput(ns("size3"), "Size 3", value = appParams$size))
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
    )
  )
}

circle <- function(input, output, session) {
  ns <- session$ns
  msg <- reactiveVal("Press Start OPI")
  resTrial <- reactiveVal(NULL)
  running <- FALSE
  finished <- reactiveVal(FALSE)
  state <- NA
  runType <- NULL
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
  output$plotres <- renderPlot(plotHeightCircle(locs(), runParams(), runType, input$nreps))
  output$textres <- renderUI(renderResultsCircle(resTrial(), res, nrow(locs()), runType))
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
  # Change number of circles
  observe({
    if(input$circles == 1) disableElements(c("radius2", "n2", "size2", "radius3", "n3", "size3"))
    if(input$circles == 2) {
      enableElements(c("radius2", "n2", "size2"))
      disableElements(c("radius3", "n3", "size3"))
    }
    if(input$circles == 3) enableElements(c("radius2", "n2", "size2", "radius3", "n3", "size3"))
  }) %>% bindEvent(input$circles, ignoreInit = TRUE)
  observe({
    req(!is.na(input$nreps))
    isolate({
      if(input$nreps < 1) updateNumericInput(session = session, "nreps", value = 1)
      if(input$nreps > 5) updateNumericInput(session = session, "nreps", value = 5)
    })
  }) %>% bindEvent(input$nreps, ignoreInit = TRUE)
  # initialize OPI
  observe({
    # Initialize OPI server
    showModal(modalDialog(title = "OPI connection", "Initializing OPI", footer = NULL))
    ShinySender$reset()
    ShinyReceiver$reset()
    # initialize server
    source("modules/circleServer.r", local = TRUE)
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
      if(length(received) >= 5)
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
    statement <- paste("opiHeightInit", runParams()$eye)
    ShinySender$push(title = "opiStatement", message = statement)
    locs(generateHeightTestLocations(input$size1, appParams$guess, runParams()))
    sendLocsCircle(locs())
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableCircleRunElements()
      enableElements(c("pause", "stop"))
      msg(paste("Running height estimation algorithm for eye", runParams()$eye))
      initRunVariables()
      runType <<- "H"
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
  # if OK to start circle perimetry
  observe({
    statement <- paste("opiCircleInit", runParams()$eye, input$nreps)
    ShinySender$push(title = "opiStatement", message = statement)
    locs(generateCircleTestLocations(input$circles,
                                     input$radius1, input$radius2, input$radius3,
                                     input$n1, input$n2, input$n3,
                                     input$size1, input$size2, input$size3,
                                     runParams(), patient()$age, input$gh - input$ddb))
    sendLocsCircle(locs())
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableCircleRunElements()
      enableElements(c("pause", "stop"))
      msg(paste("Running circle perimetry for eye", runParams()$eye))
      initRunVariables()
      runType <<- "C"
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
    if(runType == "H") finishHeightRun()
    if(runType == "C")
      showModal(modalDialog(
        textInput(ns("comments"), "Comments", value = input$comments),
        title = "The test finished successfully", "Press save to continue",
        footer = tagList(actionButton(ns("save"), "Save"))
      ))
    msg("Finished")
    running <<- FALSE
    finished(FALSE)
    enableCircleRunElements()
    disableElements(c("pause", "stop"))
    # signal to the patient that the test has finished by changing the fixation target
    signalEndOfTest(appParams$machine)
    msgtxt <- setBackground(appParams$machine, input$xfix, 0, input$target, input$tracking)
  }) %>% bindEvent(finished(), ignoreInit = TRUE)
  # save results
  observe({
    saveResults()
    newReports(TRUE)
    newCircles(TRUE)
    msg("Results have been saved")
    removeModal()
  }) %>% bindEvent(input$save, ignoreInit = TRUE)
  ##################
  # Control routines
  ##################
  # run search step
  runStep <- function() {
    if(runType == "H")
      ShinySender$push(title = "opiStatement", message = "opiHeightStepRun")
    if(runType == "C")
      ShinySender$push(title = "opiStatement", message = "opiCircleStepRun")
  }
  # get results from the trial and return if done
  getTrialResults <- function() {
    readResults()
    if(!is.null(resTrial())) {
      if(runType == "H" && resTrial()$done) {
        finished(TRUE)
        running <<- FALSE
      }
      if(runType == "C" && all(locs()$done)) {
        finished(TRUE)
        running <<- FALSE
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
      if(length(received) == 11)
        resReceived <- parseResultsCircle(runType, received, tt, tp)
      else
        msg(errortxt("Wrong number of parameters received"))
      if(!is.null(resReceived)) {
        updateLocations(resReceived)
        res <<- rbind(res, resReceived)
      }
    } else msg(errortxt(msgtxt$message))
    resTrial(resReceived)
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
    res <<- NULL
  }
  updateLocations <- function(resReceived) {
    ll <- locs()
    idx <- which(ll$x == resReceived$x & ll$y == resReceived$y)
    ll$level[idx] <- resReceived$level
    ll$th[idx] <- resReceived$th
    ll$seen[idx] <- resReceived$seen
    ll$done[idx] <- resReceived$done
    locs(ll)
  }
  finishHeightRun <- function() {
    mgh <- mean(getMeanNormalSensitivity(locs(), patient()$age))
    rp <- runParams()
    rp$gh <- round(tail(res$th, 1) - mgh, 1)
    runParams(rp)
    # save test once finished
    if(runParams()$eye == "R")
      patientTable$odgh[which(patientTable$id == patient()$id)] <<- rp$gh
    else
      patientTable$osgh[which(patientTable$id == patient()$id)] <<- rp$gh
    save(patientTable, file = "config/patientdb.rda")
    infoMessage(paste("The ZEST returned a sensitivity of", round(tail(res$th, 1), 1),
                      "dB, so the estimated height is", rp$gh, "dB.\nPatient's record updated."))
    updateNumericInput("gh", session = session, value = rp$gh)
  }
  saveResults <- function() {
    systime  <- Sys.time()
    tdate    <- format(systime, "%Y-%m-%d")
    ttime    <- format(systime, "%H:%M:%S")
    # if patient folder does not exist, then create
    dir.create("results/", showWarnings = FALSE) # create directories if they do not exist
    dir.create(paste0("results/logs/"), showWarnings = FALSE)
    fid <- paste(as.character(patient()$id), "circle", sep = "_")
    # save log first
    fnamelog <- paste0("results/logs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamelocs <- paste0("results/logs/", fid, "_locs", format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamePdf <- paste0("results/pdfs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".pdf")
    fname <- paste0("results/", fid, ".csv")
    datsave <- dat <- prepareToSaveCircle(patient(), appParams, runParams(), input$circles,
                               input$nreps, input$gh, input$ddb,
                               input$radius1, input$n1, input$size1,
                               input$radius2, input$n2, input$size2,
                               input$radius3, input$n3, input$size3,
                               input$tracking, tdate, ttime, input$comments, res)
    # if file exist, append result
    if(file.exists(fname)) datsave <- rbind(read.csv(file = fname, colClasses = "character"), datsave)
    # save test results for the patient and generate pdf
    write.csv(res, file = fnamelog, row.names = FALSE)
    locs <- locs()[,c("x", "y", "circle", "size", "th", "level")]
    if(dat$eye == "L") locs$x <- -locs$x
    locs <- locs[order(locs$x),]
    locs <- locs[order(locs$y, decreasing = TRUE),]
    write.csv(locs, file = fnamelocs, row.names = FALSE)
    write.csv(datsave, file = fname, row.names = FALSE)
    savePDF(fnamePdf, dat, locs, res)
  }
}