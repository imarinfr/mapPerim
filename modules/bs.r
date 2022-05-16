bsUI <- function(id) {
  ns <- NS(id)
  gridNames <- names(grids)
  names(gridNames) <- unname(sapply(grids, function(gg) return(gg$name)))
  algorithms <- list("ZEST" = "ZEST", "Full Threshold" = "FT", "Staircase 4-2" = "staircase")
  tagList(
    fluidRow(
      column(4, htmlOutput(ns("patient"))),
      column(2, selectInput(ns("eye"), "Eye", choices = list(Right = "R", Left = "L"), selected = "Right"))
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
        actionButton(ns("run"), label = "Search blind spot", width = "80%", disabled = TRUE)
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
    fluidRow(
      column(12, align = "center", disabled(actionButton(ns("update"), label = "Update blind spot", width = "20%"))),
    )
  )
}

bs <- function(input, output, session) {
  #########
  # Outputs
  #########
  output$patient <- renderUI(parsePatientOutput(patient()))
  output$msgconn <- renderText(msg())
  output$plotres <- renderPlot(resPlot(resTrial(), locs, input$eye, foveadb))
  output$textres <- renderUI(renderResult(resTrial(), res, nrow(locs)))
}