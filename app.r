library(OPI)
library(shiny)
library(shinydashboard)
library(shinyjs)
library(colourpicker)
library(rhandsontable)
library(DT)
library(RColorBrewer)
library(plotrix)
library(txtq)
library(future)
library(promises)
library(psyphy)
library(deldir)
# prepare to run processes in parallel
plan(multisession, split = TRUE)
# remove all threads at the end of all things
onStop(function() plan(sequential))

source("modules/settings.r", local = TRUE)
source("modules/gridgen.r", local = TRUE)
source("modules/patients.r", local = TRUE)
source("modules/bs.r", local = TRUE)
source("modules/sap.r", local = TRUE)
source("modules/supra.r", local = TRUE)
source("modules/thresh.r", local = TRUE)
source("modules/report.r", local = TRUE)
source("modules/utils.r", local = TRUE)

# global variables
settingsChanged <- reactiveVal(FALSE)
patient <- reactiveVal(initPatient())
patientdbChanged <- reactiveVal(FALSE)
opiInitialized <- reactiveVal(FALSE)
newReports <- reactiveVal(FALSE)
ShinySender <- txtq(tempfile())  # Messages from GUI to test server
ShinyReceiver <- txtq(tempfile())  # Messages from test server to GUI

# load global parameters appParams, then the patient db, then the grids
if(!file.exists("config/appParams.rda"))
  stop("please create file appParams.rda to start using the application")
load("config/appParams.rda")
if(!file.exists("config/grids.rda"))
  stop("please create file grids.rda to start using the application")
load("config/grids.rda")
if(!file.exists("config/patientdb.rda"))
  stop("please create file patientdb.rda to start using the application")
load("config/patientdb.rda")

ui <- dashboardPage(
  dashboardHeader(title = "OPI app"),
  dashboardSidebar(
    useShinyjs(),
    actionButton("settingsbtn", label = "Settings", icon = icon("cog"), width = "90%"),
    actionButton("gridgenbtn", label = "Grid Generator", icon = icon("border-none"), width = "90%"),
    actionButton("patientsbtn", label = "Patients", icon = icon("user"), width = "90%", disabled = TRUE),
    actionButton("bsbtn", label = "Map Blind Spot", icon = icon("circle"), width = "90%"),
    actionButton("sapbtn", label = "Static Automated Perimetry", icon = icon("sad-cry"), width = "90%"),
    actionButton("suprabtn", label = "Adaptive Suprathr Perimetry", icon = icon("braille"), width = "90%"),
    actionButton("thresbtn", label = "Adaptive Threshold Perimetry", icon = icon("gitter"), width = "90%"),
    actionButton("reportbtn", label = "Reports", icon = icon("file-alt"), width = "90%")
  ),
  dashboardBody(
    uiOutput("tab")
  )
)

server <- function(input, output, session) {
  # render all pages
  settingsPage <- renderUI({settingsUI("settings")})
  gridgenPage <- renderUI({gridgenUI("gridgen")})
  patientsPage <- renderUI({patientsUI("patients")})
  bsPage <- renderUI({bsUI("bs")})
  sapPage <- renderUI({sapUI("sap")})
  supraPage <- renderUI({supraUI("supra")})
  threshPage <- renderUI({threshUI("thresh")})
  reportPage <- renderUI({reportUI("report")})
  callModule(settings, "settings")
  callModule(gridgen, "gridgen")
  callModule(patients, "patients")
  callModule(bs, "bs")
  callModule(sap, "sap")
  callModule(supra, "supra")
  callModule(thresh, "thresh")
  callModule(report, "report")
  # init page
  browsePage <- "patientsPage"
  output$tab <- patientsPage
  ########
  # Events
  ########
  # check setting parameters have changed
  observe({
    if(browsePage == "settingsPage") disable("settingsbtn")
    if(browsePage == "patientsPage") disable("patientsbtn")
    load("config/grids.rda")
    load("config/patientdb.rda")
    patientdbChanged(TRUE)
    newReports(TRUE)
  }) %>% bindEvent(settingsChanged())
  # if OPI is initialized, do not allow to browse anywhere
  observe({
    if(opiInitialized()) disableAll()
    else {
      enableAll()
      if(browsePage == "blindspotPage") disable("blindspot")
      if(browsePage == "sapPage") disable("sapbtn")
      if(browsePage == "threshPage") disable("thresbtn")
      if(browsePage == "supraPage") disable("suprabtn")
    }
  }) %>% bindEvent(opiInitialized(), ignoreInit = TRUE)
  # go to settings page
  observe({
    browsePage <<- "settingsPage"
    output$tab <<- settingsPage
    disable("settingsbtn")
    lapply(c("gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "thresbtn", "suprabtn", "reportbtn"), enable)
  }) %>% bindEvent(input$settingsbtn)
  # go to grid generation page
  observe({
    browsePage <<- "gridgenPage"
    output$tab <<- gridgenPage
    disable("gridgenbtn")
    lapply(c("settingsbtn", "patientsbtn", "bsbtn", "sapbtn", "thresbtn", "suprabtn", "reportbtn"), enable)
  }) %>% bindEvent(input$gridgenbtn)
  # go to patients page
  observe({
    browsePage <<- "patientsPage"
    output$tab <<- patientsPage
    disable("patientsbtn")
    lapply(c("settingsbtn", "gridgenbtn", "bsbtn", "sapbtn", "thresbtn", "suprabtn", "reportbtn"), enable)
  }) %>% bindEvent(input$patientsbtn)
  # go to sap page
  observe({
    browsePage <<- "bsPage"
    output$tab <<- bsPage
    disable("bsbtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "sapbtn", "thresbtn", "suprabtn", "reportbtn"), enable)
  }) %>% bindEvent(input$bsbtn)
  # go to sap page
  observe({
    browsePage <<- "sapPage"
    output$tab <<- sapPage
    disable("sapbtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "bsbtn", "thresbtn", "suprabtn", "reportbtn"), enable)
  }) %>% bindEvent(input$sapbtn)
  # go to the adaptive threshold page
  observe({
    browsePage <<- "threshPage"
    output$tab <<- threshPage
    disable("thresbtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "suprabtn", "reportbtn"), enable)
  }) %>% bindEvent(input$thresbtn)
  # go to the adaptive suprathreshold page
  observe({
    browsePage <<- "supraPage"
    output$tab <<- supraPage
    disable("suprabtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "thresbtn", "reportbtn"), enable)
  }) %>% bindEvent(input$suprabtn)
  # go to reports page
  observe({
    browsePage <<- "reportPage"
    output$tab <<- reportPage
    disable("reportbtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "thresbtn", "suprabtn"), enable)
  }) %>% bindEvent(input$reportbtn)
  # close OPI server
  onSessionEnded(function() ShinySender$push(title = "CMD", message = "opiClose"))
}
# run app
shinyApp(ui, server)