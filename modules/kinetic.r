kineticUI <- function(id) {
  ns <- NS(id)
  targets <- list("Point" = 0, "Square" = 1)
  mode <- list("Normal to path" = "normals", "Follow edges" = "edges")
  tagList(
    fluidRow(
      column(7,
        fluidRow(
          column(6,
            htmlOutput(ns("patient")),
            htmlOutput(ns("initInfo"))
          ),
          column(6,
            fluidRow(
              column(7, selectInput(ns("target"), "Fix target", choices = targets, selected = 0)),
              column(5, numericInput(ns("ddb"), "\u0394dB", value = appParams$ddb))
            ),
            fluidRow(
              column(12, selectInput(ns("mode"), "Mode", choices = mode, selected = 0))
            ),
            fluidRow(
              column(6, numericInput(ns("score"), "Score", value = appParams$score, min = 0)),
              column(6, disabled(numericInput(ns("size"), "Size", value = appParams$size)))
            ),
            fluidRow(
              column(6, disabled(numericInput(ns("speed"), "speed (\u00B0/s)", value = appParams$speed, min = 0.1, max = 10))),
              column(6, numericInput(ns("resolution"), "Res (\u00B0)", value = appParams$resolution, min = 0.2)),
              column(6, hidden(disabled(numericInput(ns("offset"), "Offset (\u00B0)", value = appParams$koffset, min = 0))))
            )
          )
        )
      ),
      column(5,
        fluidRow(
          column(6, radioButtons(ns("tracking"), "Tracking", choices = c("On", "Off"), selected = "On", inline = TRUE)),
          column(6, radioButtons(ns("prior"), "Prior", choices = c("circle", "map"), selected = "map", inline = TRUE))
        ),
        br(),
        fluidRow(
          column(12, div(dataTableOutput(ns("priorTests")), style = "font-size: 70%"))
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
        actionButton(ns("kinetic"), label = "Start Test", width = "70%", disabled = TRUE)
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

kinetic <- function(input, output, session) {
  ns <- session$ns
  tsel <- reactive(!is.null(input$priorTests_rows_selected))
  row <- NULL
  priorsTable <- NULL
  priorTests <- reactiveVal(NULL)
  priorTestsProxy  <- dataTableProxy("priorTests")
  msg <- reactiveVal("Press Start OPI")
  resTrial <- reactiveVal(NULL)
  running <- FALSE
  finished <- reactiveVal(FALSE)
  state <- NA
  alg <- reactiveVal(NULL)
  # define routine to initialized all run control variables
  tp0 <- tt <- tp <- tt0 <- NULL
  #########
  # Outputs
  #########
  output$patient <- renderUI(parsePatientOutput(patient()))
  output$initInfo <- renderUI(parseRunParams(runParams()))
  output$priorTests <- renderDataTable(priorTests())
  output$msgconn <- renderText(msg())
  output$plotres <- renderPlot(plotKinetic(alg(), runParams(), input$rmin, input$rmax,
                                           input$xmin, input$xmax, input$ymin, input$ymax))
  output$textres <- renderUI(renderResultsKinetic(resTrial(), alg()))
  #########################
  # select prior tests data
  #########################
  # fill priorTests table
  observe({
    if(is.null(input$prior))
      priorsTable <<- fillPriorTestTable(patient(), "circle")
    else
      priorsTable <<- fillPriorTestTable(patient(), input$prior)
    priorTests(formatPriorTestTable(priorsTable))
  }) %>% bindEvent(patient(), ignoreInit = TRUE)
  observe({
    priorsTable <<- fillPriorTestTable(patient(), input$prior)
    priorTests(formatPriorTestTable(priorsTable))
  }) %>% bindEvent(input$prior, ignoreInit = TRUE)
  observe({
    req(newMaps())
    if(is.null(input$prior))
      priorsTable <<- fillPriorTestTable(patient(), "circle")
    else
      priorsTable <<- fillPriorTestTable(patient(), input$prior)
    priorTests(formatPriorTestTable(priorsTable))
    newMaps(FALSE)
  }) %>% bindEvent(newMaps(), ignoreInit = TRUE)
  # selected prior test
  observe({ # check if a patient has been selected or deselected
    if(!running) {
      if(tsel()) {
        row <<- input$priorTests_rows_selected
        if(checkInput()) fillPars()
      } else {
        alg(NULL)
        disableElements("kinetic")
      }
    } else selectRows(priorTestsProxy, row)
  }) %>% bindEvent(tsel(), ignoreInit = TRUE)
  # change resolution, boundary parameters, etc
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$size, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$score, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$resolution, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$offset, ignoreInit = TRUE)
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
  # kinetic perimetry mode
  observe({
    if(input$mode == "normals") {
      hide("offset")
      show("resolution")
    } else {
      hide("resolution")
      show("offset")
    }
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$mode)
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
    enableKineticRunElements()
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
    source("modules/kineticServer.r", local = TRUE)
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
      if(!is.null(alg()$locs)) enableElements("kinetic")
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
    disableElements(c("close", "kinetic"))
    enableElements("init")
    ShinySender$push(title = "CMD", message = "opiClose")
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msg(ShinyReceiver$pop()$message)
    opiInitialized(FALSE)
    ShinySender$reset()
    ShinyReceiver$reset()
  }) %>% bindEvent(input$close, ignoreInit = TRUE)
  # start kinetic perimetry
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title == "OK") {
      showModal(modalDialog(
        title = paste("Start the scotoma kinetic perimetry in eye", runParams()$eye),
        "Press 'Yes' when ready or 'Cancel'",
        footer = tagList(actionButton(ns("kineticOK"), "Start"),
                         actionButton(ns("kineticCancel"), "Cancel"))
      ))
    } else {
      msg(errortxt(msgtxt$message))
      removeModal()
    }
  }) %>% bindEvent(input$kinetic, ignoreInit = TRUE)
  # if OK to start kinetic perimetry
  observe({
    statement <- paste("opiKineticInit", runParams()$eye)
    ShinySender$push(title = "opiStatement", message = statement)
    sendKineticLocs(alg()$locs)
    sendKineticPaths(alg()$kinetic)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableKineticRunElements()
      enableElements(c("pause", "stop"))
      msg(paste("Running scotoma kinetic perimetry for eye", runParams()$eye))
      initRunVariables()
      running <<- TRUE
    } else msg(errortxt(msgtxt$message))
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$kineticOK, ignoreInit = TRUE)
  # cancel kinetic perimetry
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title != "OK") msg(errortxt(msgtxt$message))
    msg("Scotoma kinetic perimetry cancelled")
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$kineticCancel, ignoreInit = TRUE)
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
    enableKineticRunElements()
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
  runStep <- function()
    ShinySender$push(title = "opiStatement", message = "opiKineticStepRun")
  # get results from the trial and return if done
  getTrialResults <- function() {
    resTrial(readResults())
    if(!is.null(resTrial()) && all(alg()$locs$done)) {
      running <<- FALSE
      finished(TRUE)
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
      if(length(received) == 13)
        resReceived <- parseResultsKinetic(received, tt, tp)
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
    if(is.na(input$ddb) || is.na(input$mode) || is.na(input$score) ||
       is.na(input$size) || is.na(input$speed) || is.na(input$resolution) ||
       is.na(input$offset) || is.na(input$rmin) || is.na(input$rmax) ||
       is.na(input$xmin) || is.na(input$xmax) || is.na(input$ymin) || is.na(input$ymax))
      return(FALSE)
    isolate({
      if(input$score < 0) updateNumericInput(session = session, "score", value = 0)
      if(input$resolution < 0.2) updateNumericInput(session = session, "resolution", value = 0.2)
      if(input$speed < 0.1) updateNumericInput(session = session, "speed", value = 0.1)
      if(input$speed > 10) updateNumericInput(session = session, "speed", value = 10)
      if(input$rmin < 4) updateNumericInput(session = session, "rmin", value = 4)
      if(input$rmax < input$rmin + 4) updateNumericInput(session = session, "rmax", value = input$rmin + 4)
      if(input$xmin > 0) updateNumericInput(session = session, "xmin", value = 0)
      if(input$xmax < 0) updateNumericInput(session = session, "xmax", value = 0)
      if(input$ymin > 0) updateNumericInput(session = session, "ymin", value = 0)
      if(input$ymax < 0) updateNumericInput(session = session, "ymax", value = 0)
    })
    return(TRUE)
  }
  
  fillPars <- function() {
    showModal(modalDialog(title = "Kinetic perimetry initialization", "Calculating paths", footer = NULL))
    alg(initAlgorithmKinetic(priorsTable[row,], input$prior, input$ddb, input$mode, input$speed,
                              input$resolution, input$offset, input$score, input$size,
                              input$rmin, input$rmax, input$xmin, input$xmax, input$ymin, input$ymax))
    pars <- runParams()
    pars$eye <- priorsTable$eye[row]
    priorsTable$bscx[row]
    pars$bs <- data.frame(x = priorsTable$bscx[row], y = priorsTable$bscy[row])
    runParams(pars)
    removeModal()
    if(is.null(alg)) {
      disableElements("kinetic")
      errorMessage("No test paths obtained")
    } else if(opiInitialized()) enableElements("kinetic")
  }
  initRunVariables <- function() {
    resTrial(NA) # to force refresh
    resTrial(NULL)
    state <<- "run"
    finished(FALSE)
    # reset time counters
    tp0 <<- tt <<- tp <<- 0
    tt0 <<- Sys.time()
  }
  updateLocations <- function(resReceived) {
    aa <- alg()
    xini <- resReceived$xini
    yini <- resReceived$yini
    xend <- resReceived$xend
    yend <- resReceived$yend
    if(runParams()$eye == "L") {
      xini <- -xini
      xend <- -xend
    }
    idx <- which(aa$locs$xini == xini & aa$locs$yini == yini &
                   aa$locs$scotoma == resReceived$scotoma &
                   aa$locs$direction == resReceived$direction)
    aa$locs$xend[idx] <- xend
    aa$locs$yend[idx] <- yend
    aa$locs$done[idx] <- resReceived$done
    alg(aa)
  }
  saveResults <- function() {
    systime  <- Sys.time()
    tdate    <- format(systime, "%Y-%m-%d")
    ttime    <- format(systime, "%H:%M:%S")
    # if patient folder does not exist, then create
    dir.create("results/", showWarnings = FALSE) # create directories if they do not exist
    dir.create(paste0("results/logs/"), showWarnings = FALSE)
    fid <- paste(as.character(patient()$id), "kinetic", sep = "_")
    # save log first
    fnamelog <- paste0("results/logs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamelocs <- paste0("results/logs/", fid, "_locs", format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamePdf <- paste0("results/pdfs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".pdf")
    fname <- paste0("results/", fid, ".csv")
    datsave <- dat <- prepareToSaveKinetic(alg(), appParams, runParams(), input$tracking, tdate, ttime, input$comments)
    # if file exist, append result
    if(file.exists(fname)) datsave <- rbind(read.csv(file = fname, colClasses = "character"), datsave)
    # save test results for the patient and generate pdf
    write.csv(alg()$res, file = fnamelog, row.names = FALSE)
    write.csv(alg()$locs[,c("xini", "yini", "xend", "yend", "scotoma", "direction")], file = fnamelocs, row.names = FALSE)
    write.csv(datsave, file = fname, row.names = FALSE)
    savePDF(fnamePdf, dat, alg()$locs, alg()$res)
  }
}