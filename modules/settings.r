settingsUI <- function(id) {
  ns <- NS(id)
  opiImpl <- c("Compass", "SimHenson", "SimYes", "SimNo")
  stopTypeChoices <- list("Number of presentations" = "N", "Standard deviation" = "S", "Entropy" = "H")
  tagList(
    fluidRow(
      column(3, selectInput(ns("machine"), "OPI implementation", choices = opiImpl, selected = appParams$machine)),
      column(3, textInput(ns("ip"), "IP", appParams$ip)),
      column(2, numericInput(ns("port"), "Port", appParams$port)),
    ),
    fluidRow(
      column(2, disabled(numericInput(ns("size"), "Size", appParams$size))),
      column(2, numericInput(ns("ddb"), "\u0394dB", appParams$ddb)),
      column(6, offset = 2, textOutput(ns("sizeDdbTxt")))
    ),
    fluidRow(
      column(2, numericInput(ns("nreps"), "Reps", value = appParams$nreps, min = 1, max = 5)),
      column(2, numericInput(ns("resolution"), "Res (\u00B0)", value = appParams$resolution, min = 0.2)),
      column(2, numericInput(ns("score"), "Score", value = appParams$score, min = 0)),
      column(6, textOutput(ns("represcoreTxt")))
    ),
    fluidRow(
      column(2, numericInput(ns("proj"), "Proj (\u00B0)", value = appParams$proj, min = 1)),
      column(3, numericInput(ns("mextent"), "Map, Depth extent (\u00B0)", value = appParams$mextent)),
      column(6, offset = 1, textOutput(ns("mapTxt")))
    ),
    fluidRow(
      column(2, numericInput(ns("npts"), "Points", value = appParams$npts, min = 1, max = 20)),
      column(3, numericInput(ns("eextent"), "Enface extent (\u00B0)", value = appParams$eextent)),
      column(6, offset = 1, textOutput(ns("enfaceTxt")))
    ),
    fluidRow(
      column(2, numericInput(ns("eoffset"), "Offset", value = appParams$eoffset, min = 1, max = 3)),
      column(4, sliderInput(ns("position"), "Position", min = 0, max = 1, value = appParams$position, step = 0.1, ticks = FALSE))
    ),
    fluidRow(
      column(2, disabled(numericInput(ns("speed"), "speed (\u00B0/s)", value = appParams$speed, min = 0.1, max = 10))),
      column(2, disabled(numericInput(ns("koffset"), "Offset (\u00B0)", value = appParams$koffset, min = 0))),
      column(6, offset = 2, textOutput(ns("kineticTxt")))
    ),
    fluidRow(
      column(2, numericInput(ns("rmin"), "R min", value = appParams$rmin, min = 1)),
      column(2, numericInput(ns("rmax"), "R max", value = appParams$rmax, min = 8)),
      column(6, offset = 2, textOutput(ns("rTxt")))
    ),
    fluidRow(
      column(2, numericInput(ns("xmin"), "X min", value = appParams$xmin, max = 0)),
      column(2, numericInput(ns("xmax"), "X max", value = appParams$xmax, min = 0)),
      column(2, numericInput(ns("ymin"), "Y min", value = appParams$ymin, max = 0)),
      column(2, numericInput(ns("ymax"), "Y max", value = appParams$ymax, min = 0)),
      column(4, textOutput(ns("xyTxt")))
    ),
    fluidRow( 
      column(2, numericInput(ns("presTime"), "Pres time", appParams$presTime)),
      column(3, numericInput(ns("respWin"), "Resp window", appParams$respWin)),
      column(6, offset = 1, textOutput(ns("presRespTxt")))
    ),
    fluidRow(
      column(4, selectInput(ns("stopType"), "Stop type", choices = stopTypeChoices, appParams$stopType)),
      column(2, numericInput(ns("stopValue"), "Stop value", appParams$stopValue)),
      column(6, textOutput(ns("stopValueTxt")))
    ),
    fluidRow(
      column(2, numericInput(ns("minStim"), "Min stim", appParams$minStim)),
      column(2, numericInput(ns("maxStim"), "Max stim", appParams$maxStim)),
      column(6, offset = 2, textOutput(ns("stimTxt")))
    ),
    fluidRow(
      column(2, numericInput(ns("maxSeen"), "Max seen", appParams$maxSeen)),
      column(2, numericInput(ns("minNotSeen"), "Min not seen", appParams$minNotSeen)),
      column(6, offset = 2, textOutput(ns("seenTxt")))
    ),
    fluidRow(
      column(3, selectInput(ns("stimChoice"), "Stimulus choice", choices = c("mean", "median", "mode"), "mean")),
      column(6, offset = 3, textOutput(ns("choiceTxt")))
    ),
    fluidRow(
      column(2, numericInput(ns("fprate"), "FP rate", appParams$fprate)),
      column(2, numericInput(ns("fnrate"), "FN rate", appParams$fnrate))
    ),
    fluidRow(
      column(3, numericInput(ns("guess"), "Initial guess", appParams$guess)),
      column(3, numericInput(ns("priorSd"), "Prior SD", appParams$priorSd)),
      column(6, textOutput(ns("priorTxt")))
    ),
    fluidRow(
      column(3, actionButton(ns("saveSettings"), "Save settings"), offset = 3),
      column(3, actionButton(ns("loadSettings"), "Load settings"))
    )
  )
}

settings <- function(input, output, session) {
  # Text output
  output$sizeDdbTxt <- renderText("Size is fixed for Compass at 0.43 deg. Default \u0394dB to be used for
                                  Circle, Map, Enface, and Kinetic perimetry")
  output$represcoreTxt <- renderText("Default number of repetitions, resolution, and score for Circle, Map, Enface,
                                     Depth, and Kinetic perimetry")
  output$rTxt <- renderText("Default R min, R max for Circle, Map, Enface, Depth, and Kinetic perimetry")
  output$xyTxt <- renderText("Default box for Circle, Map, Enface, Depth, and Kinetic perimetry")
  output$presRespTxt <- renderText("Presentation time is fixed for Compass at 200 ms. Response window for Compass
                                   needs to be between 100 and 2680 ms and greater than presentation time.")
  output$mapTxt <- renderText("Default extent and projection for Map and Depth perimetry.")
  output$enfaceTxt <- renderText("Default points, offset, extent, and position for Enface perimetry.")
  output$kineticTxt <- renderText("Default offset and speed for Kinetic perimetry.")
  output$stopValueTxt <- renderText("Value needs to be greater than zero. For stop type \"Number of presentations\",
                                    it needs to be an integer.")
  output$stimTxt <- renderText("Minimum and maximum stimuli that will be presented by the ZEST algorithm.")
  output$seenTxt <- renderText("Will terminate if maximum stimulus is seen or minimum stimulus not seen those many times.")
  output$choiceTxt <- renderText("A true ZEST procedure uses the \"mean\" of the current pdf as the stimulus, but \"median\"
                                 and \"mode\" (as used in a QUEST procedure) are provided for your enjoyment.")
  output$priorTxt <- renderText("Initial guess and SD for the ZEST's prior probability mass function.")
  ########
  # Events
  ########
  # if any input has changed, then update appParams
  lapply(names(appParams), function(par) {
    observe({
      appParams[[par]] <<- input[[par]]
      settingsChanged(FALSE)
      settingsChanged(TRUE)
    }) %>% bindEvent(input[[par]], ignoreInit = TRUE)
  })
  # save default values
  observe({
    # Check settings are consistent
    appParams$size <- 0.43 # REMOVE ONCE SIZE CAN BE INPUT IN COMPASS
    appParams$presTime <- 200 # REMOVE ONCE PRESENTATION TIME CAN BE INPUT IN COMPASS
    updateNumericInput(session, "size", value = appParams$size) # REMOVE ONCE SIZE CAN BE INPUT IN COMPASS
    updateNumericInput(session, "presTime", value = appParams$presTime) # REMOVE ONCE PRESENTATION TIME CAN BE INPUT IN COMPASS
    save(appParams, file = "config/appParams.rda")
  }) %>% bindEvent(input$saveSettings, ignoreInit = TRUE)
  # load default values
  observe({
    load("config/appParams.rda", envir = environment(server))
    populateDefaults(session)
  }) %>% bindEvent(input$loadSettings, ignoreInit = TRUE)
}
####################
# ROUTINES
####################
# populate screen fields with saved parameter values
populateDefaults <- function(session) {
  updateSelectInput(session, "machine", selected = appParams$machine)
  updateTextInput(session, "ip", value = appParams$ip)
  updateNumericInput(session, "port", value = appParams$port)
  updateNumericInput(session, "size", value = appParams$size)
  updateNumericInput(session, "ddb", value = appParams$ddb)
  updateNumericInput(session, "nreps", value = appParams$nreps)
  updateNumericInput(session, "resolution", value = appParams$resolution)
  updateNumericInput(session, "score", value = appParams$score)
  updateNumericInput(session, "proj", value = appParams$proj)
  updateNumericInput(session, "mextent", value = appParams$mextent)
  updateNumericInput(session, "npts", value = appParams$npts)
  updateNumericInput(session, "eextent", value = appParams$eextent)
  updateNumericInput(session, "eoffset", value = appParams$eoffset)
  updateSliderInput(session, "eoffset", value = appParams$position)
  updateNumericInput(session, "speed", value = appParams$speed)
  updateNumericInput(session, "koffset", value = appParams$koffset)
  updateNumericInput(session, "rmin", value = appParams$rmin)
  updateNumericInput(session, "rmax", value = appParams$rmax)
  updateNumericInput(session, "xmin", value = appParams$xmin)
  updateNumericInput(session, "xmax", value = appParams$xmax)
  updateNumericInput(session, "ymin", value = appParams$ymin)
  updateNumericInput(session, "ymax", value = appParams$ymax)
  updateNumericInput(session, "presTime", value = appParams$presTime)
  updateNumericInput(session, "respWin", value = appParams$respWin)
  updateSelectInput(session, "stopType", selected = appParams$stopType)
  updateNumericInput(session, "stopValue", value = appParams$stopValue)
  updateNumericInput(session, "minStim", value = appParams$minStim)
  updateNumericInput(session, "maxStim", value = appParams$maxStim)
  updateNumericInput(session, "maxSeen", value = appParams$maxSeen)
  updateNumericInput(session, "minNotSeen", value = appParams$minNotSeen)
  updateSelectInput(session, "stimChoice", selected = appParams$stimChoice)
  updateNumericInput(session, "fprate", value = appParams$fprate)
  updateNumericInput(session, "fnrate", value = appParams$fnrate)
  updateNumericInput(session, "guess", value = appParams$guess)
  updateNumericInput(session, "priorSd", value = appParams$priorSd)
}