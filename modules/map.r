mapUI <- function(id) {
  ns <- NS(id)
  targets <- list("Point" = 0, "Square" = 1)
  tagList(
    fluidRow(
      column(7,
        fluidRow(
          column(6,
            htmlOutput(ns("patient")),
            htmlOutput(ns("initInfo")),
            checkboxInput(ns("space"), "Show space", value = FALSE)
          ),
          column(6,
            fluidRow(
              column(12, selectInput(ns("target"), "Fixation target", choices = targets, selected = 0))
            ),
            fluidRow(
              column(6, numericInput(ns("score"), "Score", value = appParams$score, min = 0)),
              column(6, disabled(numericInput(ns("size"), "Size", value = appParams$size)))
            ),
            fluidRow(
              column(6, numericInput(ns("resolution"), "Res (\u00B0)", value = appParams$resolution, min = 0.2)),
              column(6, numericInput(ns("extent"), "Extent (\u00B0)", value = appParams$mextent))
            ),
            fluidRow(
              column(6, numericInput(ns("nreps"), "Reps", value = appParams$nreps, min = 1, max = 5)),
              column(6, numericInput(ns("proj"), "Proj (\u00B0)", value = appParams$proj, min = 1))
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
        actionButton(ns("map"), label = "Start Test", width = "70%", disabled = TRUE)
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
  systime <- NA
  #########
  # Outputs
  #########
  output$patient <- renderUI(parsePatientOutput(patient()))
  output$initInfo <- renderUI(parseRunParams(runParams()))
  output$priorTests <- renderDataTable(priorTests())
  output$msgconn <- renderText(msg())
  output$plotres <- renderPlot(plotMap(alg(), runParams(), input$space,input$rmin, input$rmax,
                                       input$xmin, input$xmax, input$ymin, input$ymax))
  output$textres <- renderUI(renderResultsMap(resTrial(), alg()))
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
        disableElements("map")
      }
    } else selectRows(priorTestsProxy, row)
  }) %>% bindEvent(tsel(), ignoreInit = TRUE)
  # change resolution, boundary parameters, etc
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$score, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$size, ignoreInit = TRUE)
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
  }) %>% bindEvent(input$nreps, ignoreInit = TRUE)
  observe({
    req(checkInput())
    if(tsel()) fillPars()
  }) %>% bindEvent(input$proj, ignoreInit = TRUE)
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
        showModal(modalDialog(
          title = paste("Adpative algorithm update"),
          "Results saved. 'Continue' or 'Stop'?",
          footer = tagList(actionButton(ns("nextOK"), "Continue"),
                           actionButton(ns("nextCancel"), "Stop"))))
        state <<- "iddle"
      }
      if(state != "iddle") state <<- "run"
    }
  })
  # if OK to start map perimetry
  observe({
    txt <- paste("Selecting test locations for stage ", alg()$stage + 1)
    showModal(modalDialog(title = "Adpative algorithm update", txt, footer = NULL))
    if(nextStage()) state <<- "run"
    else { # if entirely done, then flag finished
      running <<- FALSE
      finished(TRUE)
    }
    removeModal()
  }) %>% bindEvent(input$nextOK, ignoreInit = TRUE)
  # stop map perimetry before next stage
  observe({
    running <<- FALSE
    finished(TRUE)
  }) %>% bindEvent(input$nextCancel, ignoreInit = TRUE)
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
      if(!is.null(alg()$locs)) enableElements("map")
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
        "Press 'Start' when ready or 'Cancel'",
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
    sendLocsMap(alg()$locs)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      statement <- paste("opiMapOpenNewLocs")
      ShinySender$push(title = "opiStatement", message = statement)
      sendNewLocsMap(which(alg()$locs$stage == 1))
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
    showModal(modalDialog(title = "Saving results", "Please wait", footer = NULL))
    saveResults(input$comments)
    newReports(TRUE)
    newMaps(TRUE)
    msg("Test finished. Results succesfully saved")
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
    if(!is.null(resTrial()) && allDoneMap(alg()$locs)) {
      txt <- paste("Stage", alg()$stage, "finished. Saving interim results")
      showModal(modalDialog(title = "Adpative algorithm update", txt, footer = NULL))
      saveResults("Interimn results. Test crashed or was finished by operator", savepdf = FALSE)
      newReports(TRUE)
      newMaps(TRUE)
      return(TRUE)
    }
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
        resReceived <- parseResultsMap(received, tt, tp)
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
    if(is.na(input$nreps) || is.na(input$resolution) || is.na(input$extent) ||
       is.na(input$score) || is.na(input$size) || is.na(input$rmin) || is.na(input$rmax) ||
       is.na(input$xmin) || is.na(input$xmax) || is.na(input$ymin) || is.na(input$ymax))
      return(FALSE)
    isolate({
      if(input$score < 0) updateNumericInput(session = session, "score", value = 0)
      if(input$resolution < 0.2) updateNumericInput(session = session, "resolution", value = 0.2)
      if(input$nreps < 1) updateNumericInput(session = session, "nreps", value = 1)
      if(input$nreps > 5) updateNumericInput(session = session, "nreps", value = 5)
      if(input$proj < 1) updateNumericInput(session = session, "proj", value = 1)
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
    showModal(modalDialog(title = "Map perimetry initialization", "Selecting initial test locations", footer = NULL))
    alg(initAlgorithmMap(priorsTable[row,], input$prior, input$nreps,
                         input$resolution, input$extent, input$score, input$size,
                         input$rmin, input$rmax, input$xmin, input$xmax, input$ymin, input$ymax))
    pars <- runParams()
    pars$eye <- priorsTable$eye[row]
    priorsTable$bscx[row]
    pars$bs <- data.frame(x = priorsTable$bscx[row], y = priorsTable$bscy[row])
    runParams(pars)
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
  nextStage <- function() {
    # get current state parameters
    aa <- alg()
    locs <- filterScotomata(scotomata(aa$locs, aa$subj$bscx, aa$subj$bscy, aa$tiles), aa$score)
    # if all locations were seen in the last stage, then end the test
    if(sum(locs$scotoma[locs$stage == aa$stage]) == 0) return(FALSE)
    stage <- aa$stage + 1
    aa$r <- aa$r + input$proj
    # fit scotoma paths from current results
    aa$paths <- lapply(unique(locs$scotoma[locs$scotoma > 0]), function(scotoma)
      scotomaPaths(locs, aa$subj$bscx, aa$subj$bscy, scotoma))
    # project the paths
    locs$region <- locsRegions(locs, aa$paths, aa$subj$bscx, aa$subj$bscy, aa$resolution, aa$extent, aa$r)
    # select locations inside the projected scotoma
    locs$stage[locs$region > 0 & locs$stage == 0] <- stage
    idx <- which(locs$stage == stage)
    if(length(idx) == 0 ) return(FALSE) # if no new locations, then return no new stage
    # if new test locations, then send them to server
    statement <- paste("opiMapOpenNewLocs")
    ShinySender$push(title = "opiStatement", message = statement)
    sendNewLocsMap(idx)
    while(ShinyReceiver$empty()) Sys.sleep(0.1)
    msgtxt <- ShinyReceiver$pop()
    if(msgtxt$title == "OK") {
      # update algorithm state
      aa$stage <- stage
      aa$locs$region <- locs$region
      aa$locs$scotoma <- locs$scotoma
      aa$locs$stage <- locs$stage
      alg(aa)
      msg(paste("Stage ", stage, " for mapping perimetry started for eye", runParams()$eye))
      return(TRUE)
    } else msg(errortxt(msgtxt$message))
  }
  saveResults <- function(comments, savepdf = TRUE) {
    tdate <- format(systime, "%Y-%m-%d")
    ttime <- format(systime, "%H:%M:%S")
    # if patient folder does not exist, then create
    dir.create("results/", showWarnings = FALSE) # create directories if they do not exist
    dir.create(paste0("results/logs/"), showWarnings = FALSE)
    fid <- paste(as.character(patient()$id), "map", sep = "_")
    # save log first
    fnamelog <- paste0("results/logs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamelocs <- paste0("results/logs/", fid, "_locs", format(systime, "_%Y%m%d_%H%M%S"), ".csv")
    fnamePdf <- paste0("results/pdfs/", fid, format(systime, "_%Y%m%d_%H%M%S"), ".pdf")
    fname <- paste0("results/", fid, ".csv")
    locs <- scotomata(alg()$locs[alg()$locs$stage > 0,], alg()$subj$bscx, alg()$subj$bscy, alg()$tiles)
    locs$scotoma[locs$scotoma > 0] <- locs$region[locs$scotoma > 0]
    datsave <- dat <- prepareToSaveMap(alg(), locs, appParams, runParams(), input$tracking, tdate, ttime, comments)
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
    write.csv(locs[, c("x", "y", "r", "scotoma", "region", "stage", "size", "th", "level")], file = fnamelocs, row.names = FALSE)
    write.csv(datsave, file = fname, row.names = FALSE)
    if(savepdf) savePDF(fnamePdf, dat, locs[locs$region > 0,], alg()$res)
  }
}