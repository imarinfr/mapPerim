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
      column(2, numericInput(ns("size"), "Default size", appParams$size)),
      column(2, numericInput(ns("ddb"), "Default \u0394dB", appParams$ddb)),
      column(6, offset = 2, textOutput(ns("sizeDdbTxt")))
    ),
    fluidRow( 
      column(2, numericInput(ns("presTime"), "Pres time", appParams$presTime)),
      column(2, numericInput(ns("respWin"), "Resp window", appParams$respWin)),
      column(6, offset = 2, textOutput(ns("presRespTxt")))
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
                                  Circle, Map, and Kinetic perimetry")
  output$presRespTxt <- renderText("Presentation time is fixed for Compass at 200 ms. Response window for Compass
                                   needs to be between 100 and 2680 ms and greater than presentation time.")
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