reportUI <- function(id) {
  testTypes <- list("Static" = "sap", "Circle" = "circle", "Map" = "map", "Enface" = "enface", "Depth" = "depth", "Kinetic" = "kinetic")
  ns <- NS(id)
  tagList(
    fluidRow(
      column(3, br(), br(), radioButtons(ns("type"), "Perimetry Type", choices = testTypes, selected = "map")),
      column(9, div(dataTableOutput(ns("records")), style = "font-size: 70%"))
    ),
    br(),
    fluidRow(column(8, plotOutput(ns("plotres"))), column(4, htmlOutput(ns("textres")))),
    fluidRow(column(8, align = "center", disabled(actionButton(ns("genpdf"), "Generate PDF"))))
  )
}

report <- function(input, output, session) {
  ns <- session$ns
  rsel <- reactive(!is.null(input$records_rows_selected))
  record <- reactiveVal(NULL)
  locs <- reactiveVal(NULL)
  res <- reactiveVal(NULL)
  eye <- NULL
  foveadb <- NULL
  reports <- NULL
  reportTable <- reactiveVal(NULL)
  #########
  # outputs
  #########
  output$records <- renderDataTable(reportTable())
  output$plotres <- renderPlot(showPlot(record(), locs()))
  output$textres <- renderUI(HTML(generateReport(record(), res(), locs())))
  ########
  # Events
  ########
  # if there are new reports
  observe({
      newReports(FALSE)
      reports <<- selectReports(getReports(patientTable), input$type)
      reportTable(formatReportTable(reports))
    }
  ) %>% bindEvent(newReports())
  # fill priorTests table
  observe({
    reports <<- selectReports(getReports(patientTable), input$type)
    reportTable(formatReportTable(reports))
  }) %>% bindEvent(input$type)
  # selected record
  observe({
    if(rsel()) {
      results <- getResults(reports[input$records_rows_selected,])
      if(results$record$testType == "map") {
        showModal(modalDialog(title = "Report generation", "Doing the thing", footer = NULL))
      }
      if(input$type == "map") {
        locs(filterScotomata(results$locs, results$record$score))
        results$record$nscotomata <- length(unique(locs()$scotoma[locs()$scotoma > 0]))
      } else locs(results$locs)
      record(results$record)
      res(results$res)
      enable("genpdf")
      if(results$record$testType == "map") removeModal()
    } else {
      record(NULL)
      res(NULL)
      locs(NULL)
      disable("genpdf")
    }
  }) %>% bindEvent(rsel(), ignoreInit = TRUE)
  # selected patient
  observe({
    tdate <- format(as.Date(record()$date), "%Y%m%d")
    ttime <- gsub(":", "", record()$time)
    fname <- paste(record()$id, record()$testType, tdate, ttime, sep = "_")
    fname <- paste0("results/pdfs/", fname, ".pdf")
    savePDF(fname, record(), locs(), res())
    txt <- "The report has been generated as a PDF file and saved in"
    txt <- paste(txt, substr(fname, 4, nchar(fname)))
    showModal(modalDialog(title = "Report generated", txt, easyClose = TRUE))
  }) %>% bindEvent(input$genpdf)
}