library(OPI)
library(shiny)
library(shinydashboard)
library(shinyjs)
library(shinyFiles)
library(colourpicker)
library(rhandsontable)
library(DT)
library(RColorBrewer)
library(plotrix)
library(txtq)
library(future)
library(promises)
library(deldir)
library(spatstat.geom)
library(visualFields)
# prepare to run processes in parallel
plan(multisession, split = TRUE)
# remove all threads at the end of all things
onStop(function() plan(sequential))
options(future.globals.maxSize = 1000 * 1024^2)

source("modules/settings.r", local = TRUE)
source("modules/utils.r", local = TRUE)
source("modules/spatUtils.r", local = TRUE)
source("modules/gridgen.r", local = TRUE)
source("modules/gridgenUtils.r", local = TRUE)
source("modules/patients.r", local = TRUE)
source("modules/patientUtils.r", local = TRUE)
source("modules/bs.r", local = TRUE)
source("modules/bsUtils.r", local = TRUE)
source("modules/sap.r", local = TRUE)
source("modules/sapUtils.r", local = TRUE)
source("modules/circle.r", local = TRUE)
source("modules/circleUtils.r", local = TRUE)
source("modules/map.r", local = TRUE)
source("modules/mapUtils.r", local = TRUE)
source("modules/enface.r", local = TRUE)
source("modules/enfaceUtils.r", local = TRUE)
source("modules/depth.r", local = TRUE)
source("modules/depthUtils.r", local = TRUE)
source("modules/kinetic.r", local = TRUE)
source("modules/kineticUtils.r", local = TRUE)
source("modules/report.r", local = TRUE)
source("modules/reportUtils.r", local = TRUE)

# global variables
settingsChanged <- reactiveVal(FALSE)
patient <- reactiveVal(initPatient())
runParams <- reactiveVal(initRunParams())
opiInitialized <- reactiveVal(FALSE)
newCircles <- reactiveVal(FALSE)
newMaps <- reactiveVal(FALSE)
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
  dashboardHeader(title = "mapPerim"),
  dashboardSidebar(
    useShinyjs(),
    actionButton("settingsbtn", label = "Settings", icon = icon("wrench",  lib = "glyphicon"), width = "90%"),
    actionButton("gridgenbtn", label = "Grid Generator", icon = icon("cog",  lib = "glyphicon"), width = "90%"),
    actionButton("patientsbtn", label = "Patients", icon = icon("user",  lib = "glyphicon"), width = "90%", disabled = TRUE),
    actionButton("bsbtn", label = "Search Blind Spot", icon = icon("search",  lib = "glyphicon"), width = "90%"),
    actionButton("sapbtn", label = "Static Perimetry", icon = icon("th",  lib = "glyphicon"), width = "90%"),
    actionButton("circlebtn", label = "Circle Perimetry", icon = icon("repeat",  lib = "glyphicon"), width = "90%"),
    actionButton("mapbtn", label = "Map Perimetry", icon = icon("map-marker",  lib = "glyphicon"), width = "90%"),
    actionButton("enfacebtn", label = "Enface Perimetry", icon = icon("resize-full",  lib = "glyphicon"), width = "90%"),
    actionButton("depthbtn", label = "Depth Perimetry", icon = icon("signal",  lib = "glyphicon"), width = "90%"),
    actionButton("kineticbtn", label = "Kinetic Perimetry", icon = icon("random",  lib = "glyphicon"), width = "90%"),
    actionButton("reportbtn", label = "Reports", icon = icon("file",  lib = "glyphicon"), width = "90%")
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
  circlePage <- renderUI({circleUI("circle")})
  mapPage <- renderUI({mapUI("map")})
  enfacePage <- renderUI({enfaceUI("enface")})
  depthPage <- renderUI({depthUI("depth")})
  kineticPage <- renderUI({kineticUI("kinetic")})
  reportPage <- renderUI({reportUI("report")})
  moduleServer("settings", settings)
  moduleServer("gridgen", gridgen)
  moduleServer("patients", patients)
  moduleServer("bs", bs)
  moduleServer("sap", sap)
  moduleServer("circle", circle)
  moduleServer("map", map)
  moduleServer("enface", enface)
  moduleServer("depth", depth)
  moduleServer("kinetic", kinetic)
  moduleServer("report", report)
  # init page
  browsePage <- "patientsPage"
  output$tab <- patientsPage
  ########
  # Events
  ########
  # check setting parameters have changed
  observe({
    if(browsePage == "settingsPage") disable("settingsbtn")
    load("config/grids.rda")
  }) %>% bindEvent(settingsChanged())
  # if OPI is initialized, do not allow to browse anywhere
  observe({
    if(opiInitialized()) disableAll()
    else {
      enableAll()
      if(browsePage == "bsPage") disable("bsbtn")
      if(browsePage == "sapPage") disable("sapbtn")
      if(browsePage == "circlePage") disable("circlebtn")
      if(browsePage == "mapPage") disable("mapbtn")
      if(browsePage == "enfacePage") disable("enfacebtn")
      if(browsePage == "depthPage") disable("depthbtn")
      if(browsePage == "kineticPage") disable("kineticbtn")
    }
  }) %>% bindEvent(opiInitialized(), ignoreInit = TRUE)
  # go to settings page
  observe({
    browsePage <<- "settingsPage"
    output$tab <<- settingsPage
    disable("settingsbtn")
    lapply(c("gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "enfacebtn", "depthbtn", "kineticbtn", "reportbtn"), enable)
  }) %>% bindEvent(input$settingsbtn)
  # go to grid generation page
  observe({
    browsePage <<- "gridgenPage"
    output$tab <<- gridgenPage
    disable("gridgenbtn")
    lapply(c("settingsbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "enfacebtn", "depthbtn", "kineticbtn", "reportbtn"), enable)
  }) %>% bindEvent(input$gridgenbtn)
  # go to patients page
  observe({
    browsePage <<- "patientsPage"
    output$tab <<- patientsPage
    disable("patientsbtn")
    lapply(c("settingsbtn", "gridgenbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "enfacebtn", "depthbtn", "kineticbtn", "reportbtn"), enable)
  }) %>% bindEvent(input$patientsbtn)
  # go to sap page
  observe({
    browsePage <<- "bsPage"
    output$tab <<- bsPage
    disable("bsbtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "sapbtn", "circlebtn", "mapbtn", "enfacebtn", "depthbtn", "kineticbtn", "reportbtn"), enable)
  }) %>% bindEvent(input$bsbtn)
  # go to sap page
  observe({
    browsePage <<- "sapPage"
    output$tab <<- sapPage
    disable("sapbtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "bsbtn", "circlebtn", "mapbtn", "enfacebtn", "depthbtn", "kineticbtn", "reportbtn"), enable)
  }) %>% bindEvent(input$sapbtn)
  # go to circle perimetry
  observe({
    browsePage <<- "circlePage"
    output$tab <<- circlePage
    disable("circlebtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "mapbtn", "enfacebtn", "depthbtn", "kineticbtn", "reportbtn"), enable)
  }) %>% bindEvent(input$circlebtn)
  # go to the adaptive scotoma mapping page
  observe({
    browsePage <<- "mapPage"
    output$tab <<- mapPage
    disable("mapbtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "enfacebtn", "depthbtn", "kineticbtn", "reportbtn"), enable)
  }) %>% bindEvent(input$mapbtn)
  # go to the adaptive scotoma mapping page
  observe({
    browsePage <<- "enfacePage"
    output$tab <<- enfacePage
    disable("enfacebtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "depthbtn", "kineticbtn", "reportbtn"), enable)
  }) %>% bindEvent(input$enfacebtn)
  # go to the adaptive depth page
  observe({
    browsePage <<- "depthPage"
    output$tab <<- depthPage
    disable("depthbtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "enfacebtn", "kineticbtn", "reportbtn"), enable)
  }) %>% bindEvent(input$depthbtn)
  # go to the kinetic page
  observe({
    browsePage <<- "kineticPage"
    output$tab <<- kineticPage
    disable("kineticbtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "enfacebtn", "depthbtn", "reportbtn"), enable)
  }) %>% bindEvent(input$kineticbtn)
  # go to reports page
  observe({
    browsePage <<- "reportPage"
    output$tab <<- reportPage
    disable("reportbtn")
    lapply(c("settingsbtn", "gridgenbtn", "patientsbtn", "bsbtn", "sapbtn", "circlebtn", "mapbtn", "enfacebtn", "depthbtn", "kineticbtn"), enable)
  }) %>% bindEvent(input$reportbtn)
  # close OPI server
  onSessionEnded(function() ShinySender$push(title = "CMD", message = "opiClose"))
}
# run app
shinyApp(ui, server)