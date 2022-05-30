mapUI <- function(id) {
  ns <- NS(id)
  targets <- list("Point" = 0, "Square" = 1)
  tagList(
    fluidRow(
      column(3,
        htmlOutput(ns("patient")),
        htmlOutput(ns("initInfo"))
      ),
      column(3,
        fluidRow(
          column(12, selectInput(ns("target"), "Fixation target", choices = targets, selected = 0))
        ),
        fluidRow(
          column(6, numericInput(ns("res"), "Res (\u00B0)", value = 1)),
          column(6, numericInput(ns("nreps"), "Reps", value = 2))
        ),
        fluidRow(
          column(6, numericInput(ns("par3"), "PAR3", value = 3)),
        ),
        br(), br(), br(), br()
      ),
      column(6,
        fluidRow(
          column(6, radioButtons(ns("tracking"), "Tracking", choices = c("On", "Off"), selected = "On", inline = TRUE)),
          column(6, radioButtons(ns("prior"), "Prior", choices = c("circle", "map"), selected = "circle", inline = TRUE))
        ),
        fluidRow(
          column(12, div(dataTableOutput(ns("priorTests")), style = "font-size: 75%"))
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
        actionButton(ns("map"), label = "Map Perimetry", width = "70%", disabled = TRUE)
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

map <- function(input, output, session) {
  ns <- session$ns
  psel <- reactive(!is.null(input$priorTests_rows_selected))
  priorsTable <- NULL
  priorTests <- reactiveVal(NULL)
  msg <- reactiveVal("Press Start OPI")
  resTrial <- reactiveVal(NULL)
  running <- FALSE
  finished <- reactiveVal(FALSE)
  state <- NA
  res <- NULL
  locs <- reactiveVal(NULL)
  # define routine to initialized all run control variables
  tp0 <- tt <- tp <- tt0 <- NULL
  #########
  # Outputs
  #########
  output$patient <- renderUI(parsePatientOutput(patient()))
  output$initInfo <- renderUI(parseRunParams(runParams()))
  output$priorTests <- renderDataTable(priorTests())
  output$msgconn <- renderText(msg())
  output$plotres <- renderPlot(mapPlot(locs(), runParams()))
  output$textres <- renderUI(renderMapResult(resTrial(), res, nrow(locs())))
  #########################
  # select prior tests data
  #########################
  # fill priorTests table
  observe({
    if(is.null(input$prior))
      priorsTable <<- fillPriorTestTableMap(patient(), "circle")
    else
      priorsTable <<- fillPriorTestTableMap(patient(), input$prior)
    priorTests(formatPriorTestTableMap(priorsTable))
  }) %>% bindEvent(patient(), ignoreInit = TRUE)
  observe({
    priorsTable <<- fillPriorTestTableMap(patient(), input$prior)
    priorTests(formatPriorTestTableMap(priorsTable))
  }) %>% bindEvent(input$prior, ignoreInit = TRUE)
  observe({
    req(newMaps())
    if(is.null(input$prior))
      priorsTable <<- fillPriorTestTableMap(patient(), "circle")
    else
      priorsTable <<- fillPriorTestTableMap(patient(), input$prior)
    priorTests(formatPriorTestTableMap(priorsTable))
    newMaps(FALSE)
  }) %>% bindEvent(newMaps(), ignoreInit = TRUE)
  # selected prior test
  observe({
    if(psel()) {# check if a patient has been selected or deselected
      locs(getPriorTestLocationsMap(priorsTable[input$priorTests_rows_selected,], input$prior))
      if(opiInitialized()) enableElements("map")
    } else {
      locs(NULL)
      disableElements("map")
    }
  }) %>% bindEvent(psel(), ignoreInit = TRUE)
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
    enableMapRunElements()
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
    source("modules/mapServer.r", local = TRUE)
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
      if(!is.null(input$priorTests_rows_selected)) enableElements("map")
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
    disableElements(c("close", "map"))
    enableElements("init")
    ShinySender$push(title = "CMD", message = "opiClose")
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msg(ShinyReceiver$pop()$message)
    opiInitialized(FALSE)
    ShinySender$reset()
    ShinyReceiver$reset()
  }) %>% bindEvent(input$close, ignoreInit = TRUE)
  # start mapping perimetry
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title == "OK") {
      showModal(modalDialog(
        title = paste("Start the scotoma mapping perimetry in eye", runParams()$eye),
        "Press 'Yes' when ready or 'Cancel'",
        footer = tagList(actionButton(ns("mapOK"), "Start"),
                         actionButton(ns("mapCancel"), "Cancel"))
      ))
    } else {
      msg(errortxt(msgtxt$message))
      removeModal()
    }
  }) %>% bindEvent(input$map, ignoreInit = TRUE)
  # if OK to start map perimetry
  observe({
    statement <- paste("opiMapInit", runParams()$eye, input$nreps)
    ShinySender$push(title = "opiStatement", message = statement)
    sendMapLocs(locs())
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      disableMapRunElements()
      enableElements(c("pause", "stop"))
      msg(paste("Running scotoma mapping perimetry for eye", runParams()$eye))
      initRunVariables()
      running <<- TRUE
    } else msg(errortxt(msgtxt$message))
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$mapOK, ignoreInit = TRUE)
  # cancel map perimetry
  observe({
    msgtxt <- setBackground(appParams$machine, 0, 0, input$target, input$tracking)
    if(msgtxt$title != "OK") {
      msg(errortxt(msgtxt$message))
    }
    msg("Scotoma mapping perimetry cancelled")
    removeModal()
    Sys.sleep(0.5)
  }) %>% bindEvent(input$mapCancel, ignoreInit = TRUE)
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
    enableMapRunElements()
    disableElements(c("pause", "stop"))
    # signal to the patient that the test has finished by changing the fixation target
    signalEndOfTest(appParams$machine)
    msgtxt <- setBackground(appParams$machine, input$xfix, 0, input$target, input$tracking)
  }) %>% bindEvent(finished(), ignoreInit = TRUE)
  # save results
  observe({
    saveResults()
    newReports(TRUE)
    newMaps(TRUE)
    msg("Results have been saved")
    removeModal()
  }) %>% bindEvent(input$save, ignoreInit = TRUE)
  
  ##################
  # Control routines
  ##################
  # run search step
  runStep <- function(type)
    ShinySender$push(title = "opiStatement", message = "opiMapStepRun")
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
      if(length(received) == 11)
        resReceived <- parseMapResults(received, tt, tp)
      else
        msg(errortxt("Wrong number of parameters received"))
      if(!is.null(resReceived)) {
        updateLocations(resReceived)
        res <<- rbind(res, resReceived)
      }
    } else msg(errortxt(msgtxt$message))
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
  saveResults <- function() {
    systime  <- Sys.time()
    tdate    <- format(systime, "%Y-%m-%d")
    ttime    <- format(systime, "%H:%M:%S")
    # if patient folder does not exist, then create
    dir.create("results/", showWarnings = FALSE) # create directories if they do not exist
    dir.create(paste0("results/logs/"), showWarnings = FALSE)
    fid <- paste(as.character(patient()$id), "map", sep = "_")
    # save log first
    fnamelog <- paste0("results/logs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamelocs <- paste0("results/logs/", fid, "_locs", format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamePdf <- paste0("results/pdfs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".pdf")
    fname <- paste0("results/", fid, ".csv")
    dat <- prepareToSaveMap(patient(), appParams, runParams(), input$nreps,
                            input$tracking, tdate, ttime, input$comments, res)
    # if file exist, append result
    if(file.exists(fname)) dat <- rbind(read.csv(file = fname, colClasses = "character"), dat)
    # save test results for the patient and generate pdf
    write.csv(res, file = fnamelog, row.names = FALSE)
    write.csv(locs()[,c("x", "y", "size", "th", "level")], file = fnamelocs, row.names = FALSE)
    write.csv(dat, file = fname, row.names = FALSE)
    #savePDFMap(fnamePdf, tail(dat, 1), locs(), res)
  }
}