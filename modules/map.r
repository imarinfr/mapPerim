mapUI <- function(id) {
  ns <- NS(id)
  targets <- list("Point" = 0, "Square" = 1)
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
              column(7, selectInput(ns("target"), "Fixation", choices = targets, selected = 0)),
              column(5, numericInput(ns("nreps"), "Reps", value = 2))
            ),
            fluidRow(
              column(6, numericInput(ns("resolution"), "Res (\u00B0)", value = 2)),
              column(6, numericInput(ns("extent"), "Extent (\u00B0)", value = 4))
            ),
            fluidRow(
              column(6, numericInput(ns("score"), "Score", value = 2)),
              column(6, numericInput(ns("size"), "Size", value = 0.43))
            ),
            fluidRow(
              column(5, numericInput(ns("proj"), "Proj (\u00B0)", value = 3)),
              column(7, checkboxInput(ns("space"), "Space", value = FALSE))
            )
          )
        )
      ),
      column(5,
        fluidRow(
          column(6, radioButtons(ns("tracking"), "Tracking", choices = c("On", "Off"), selected = "On", inline = TRUE)),
          column(6, radioButtons(ns("prior"), "Prior", choices = c("circle", "map"), selected = "circle", inline = TRUE))
        ),
        br(),
        fluidRow(
          column(12, div(dataTableOutput(ns("priorTests")), style = "font-size: 70%"))
        )
      )
    ),
    br(),
    fluidRow(
      column(2, numericInput(ns("rmin"), "R min", value = 6)),
      column(2, numericInput(ns("rmax"), "R max", value = 30)),
      column(2, numericInput(ns("xmin"), "X min", value = -30)),
      column(2, numericInput(ns("xmax"), "X max", value = 30)),
      column(2, numericInput(ns("ymin"), "Y min", value = -30)),
      column(2, numericInput(ns("ymax"), "Y max", value = 30))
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
  output$plotres <- renderPlot(mapPlot(alg(), runParams(), input$space))
  output$textres <- renderUI(renderMapResult(resTrial(), alg()))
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
  observe({ # check if a patient has been selected or deselected
    if(!running) {
      if(tsel()) {
        row <<- input$priorTests_rows_selected
        fillAlg()
      } else {
        alg(NULL)
        disableElements("map")
      }
    } else selectRows(priorTestsProxy, row)
  }) %>% bindEvent(tsel(), ignoreInit = TRUE)
  # change resolution, boundary parameters, etc
  observe({
    if(tsel()) fillAlg()
  }) %>% bindEvent(input$extent, ignoreInit = TRUE)
  observe({
    if(tsel()) fillAlg()
  }) %>% bindEvent(input$size, ignoreInit = TRUE)
  observe({
    if(tsel()) fillAlg()
  }) %>% bindEvent(input$resolution, ignoreInit = TRUE)
  observe({
    if(tsel()) fillAlg()
  }) %>% bindEvent(input$score, ignoreInit = TRUE)
  observe({
    if(tsel()) fillAlg()
  }) %>% bindEvent(input$rmin, ignoreInit = TRUE)
  observe({
    if(tsel()) fillAlg()
  }) %>% bindEvent(input$rmax, ignoreInit = TRUE)
  observe({
    if(tsel()) fillAlg()
  }) %>% bindEvent(input$xmin, ignoreInit = TRUE)
  observe({
    if(tsel()) fillAlg()
  }) %>% bindEvent(input$xmax, ignoreInit = TRUE)
  observe({
    if(tsel()) fillAlg()
  }) %>% bindEvent(input$ymin, ignoreInit = TRUE)
  observe({
    if(tsel()) fillAlg()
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
    sendMapLocs(alg()$locs)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      statement <- paste("opiMapOpenNewLocs")
      ShinySender$push(title = "opiStatement", message = statement)
      sendNewLocs(which(alg()$locs$stage == 1))
      while(ShinyReceiver$empty()) Sys.sleep(0.1)
      msgtxt <- ShinyReceiver$pop()
      if(msgtxt$title == "OK") {
        disableMapRunElements()
        enableElements(c("pause", "stop"))
        msg(paste("Running scotoma mapping perimetry for eye", runParams()$eye))
        initRunVariables()
        running <<- TRUE
        } else msg(errortxt(msgtxt$message))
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
    if(!is.null(resTrial()))
      if(all(alg()$locs$done[alg()$locs$region > 0])) {
        txt <- paste("Selecting test locations for stage ", alg()$stage + 1)
        showModal(modalDialog(title = "Adpative algorithm update", txt, footer = NULL))
        if(nextStage() && all(alg()$locs$done[alg()$locs$region > 0])) { # we are done
            running <<- FALSE
            finished(TRUE)
        }
        removeModal()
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
  fillAlg <- function() {
    showModal(modalDialog(title = "Adpative algorithm initialization", "Selecting initial test locations", footer = NULL))
    alg(initialTestLocations(priorsTable[row,], input$prior, input$nreps,
                             input$resolution, input$extent, input$score, input$size,
                             input$rmin, input$rmax, input$xmin, input$xmax, input$ymin, input$ymax))
    removeModal()
    if(is.null(alg())) {
      disableElements("map")
      errorMessage("No test regions found")
    } else if(opiInitialized()) enableElements("map")
  }
  initRunVariables <- function() {
    resTrial(NA) # to force refresh
    resTrial(NULL)
    state <<- "run"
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
    idx <- which(aa$locs$x == resReceived$x & aa$locs$y == resReceived$y)
    aa$locs$level[idx] <- resReceived$level
    aa$locs$th[idx] <- resReceived$th
    aa$locs$seen[idx] <- resReceived$seen
    aa$locs$done[idx] <- resReceived$done
    alg(aa)
  }
  nextStage <- function() {
    # get current state parameters
    aa <- alg()
    aa$locs <- scotomata(alg()$locs, alg()$tiles)
    stage <- alg()$stage + 1
    aa$r <- aa$r + input$proj
    # fit scotoma paths from current results
    paths <- lapply(1:max(aa$locs$scotoma), function(scotoma)
      scotomaPaths(aa$locs, aa$subj$bscx, aa$subj$bscy, scotoma, input$resolution))
    paths[sapply(paths, is.null)] <- aa$paths[sapply(paths, is.null)]
    aa$paths <- paths
    # project the paths
    aa$locs$region <- locsRegions(aa$locs, aa$paths, aa$subj$bscx, aa$subj$bscy, aa$resolution, aa$extent, aa$r)
    # select locations inside the projected scotoma
    aa$locs$stage[aa$locs$region > 0 & aa$locs$stage == 0] <- stage
    idx <- which(aa$locs$stage == stage)
    if(length(idx) == 0 ) return(TRUE) # if no new locations, then return
    # if new test locations, then send them to server
    statement <- paste("opiMapOpenNewLocs")
    ShinySender$push(title = "opiStatement", message = statement)
    sendNewLocs(idx)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      # update algorithm state
      aa$stage <- stage
      alg(aa)
      msg(paste("Stage ", stage, " for mapping perimetry started for eye", runParams()$eye))
      return(TRUE)
    } else msg(errortxt(msgtxt$message))
    return(FALSE) # something went wrong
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
    dat <- prepareToSaveMap(alg(), appParams, runParams(), input$tracking, tdate, ttime, input$comments)
    # if file exist, append result
    if(file.exists(fname)) dat <- rbind(read.csv(file = fname, colClasses = "character"), dat)
    # save test results for the patient and generate pdf
    write.csv(alg()$res, file = fnamelog, row.names = FALSE)
    locs <- scotomata(alg()$locs, alg()$tiles)
    locs$scotoma[locs$scotoma > 0] <- locs$region[locs$scotoma > 0]
    write.csv(locs[locs$region > 0, c("x", "y", "r", "scotoma", "region", "stage", "size", "th", "level")], file = fnamelocs, row.names = FALSE)
    write.csv(dat, file = fname, row.names = FALSE)
    #savePDFMap(fnamePdf, tail(dat, 1), alg()$locs, alg()$res)
  }
}