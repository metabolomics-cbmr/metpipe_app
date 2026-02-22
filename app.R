library(shiny)
library(shinyFiles)
library(shinyjs)
library(ggplot2)
library(plotly)
library(dplyr)
library(tidyverse)
library(openxlsx)
library(DT)

# wd <- dirname(rstudioapi::getSourceEditorContext()$path)
# setwd(wd)

# rsconnect::deployApp("H:/Documents/CBMR_workflow/Data_explorer")

#rsconnect::setAccountInfo(name='', token='', secret='')
#rsconnect::configureApp("data_explorer", size="large")

options(shiny.maxRequestSize=30*1024^2)
source(file.path("utils", "helpers.R"),  local = TRUE)
source(file.path("utils", "server_util.R"),  local = TRUE)

ui <- function(request) {
  navbarPage(
  title = "CBMR-Metabolomics",
  fluid=TRUE,
  theme = "flatly.css",
  source(file.path("ui", "ui_01_01_randomization.R"),             local = TRUE)$value,
  source(file.path("ui", "ui_01_02_sample_list.R"),             local = TRUE)$value,
  source(file.path("ui", "ui_02_match_library.R"),           local = TRUE)$value,
  source(file.path("ui", "ui_03_rt_mapping.R"),              local = TRUE)$value,
  source(file.path("ui", "ui_04_calibration.R"),             local = TRUE)$value,
  #source(file.path("ui", "ui_05_preprocessing_workflow.R"),  local = TRUE)$value,
  source(file.path("ui", "ui_06_import.R"),                  local = TRUE)$value,
  source(file.path("ui", "ui_07_preprocess.R"),              local = TRUE)$value
  #source(file.path("ui", "ui_08_analysis.R"),                local = TRUE)$value
  
  #source(file.path("ui", "ui_09_nph.R"),                     local = TRUE)$value

)}

server <- function(input, output, session) {

  session$onSessionEnded(function() {
    stopApp()
  })

  source(file.path("server", "server_01_01_randomization.R"),             local = TRUE)$value
  source(file.path("server", "server_01_02_sample_list.R"),             local = TRUE)$value
  source(file.path("server", "server_02_match_library.R"),           local = TRUE)$value
  source(file.path("server", "server_03_rt_mapping.R"),              local = TRUE)$value
  source(file.path("server", "server_04_calibration.R"),             local = TRUE)$value
  #source(file.path("server", "server_05_preprocessing_workflow.R"),  local = TRUE)$value
  source(file.path("server", "server_06_import.R"),                  local = TRUE)$value
  source(file.path("server", "server_07_preprocess.R"),              local = TRUE)$value
  #source(file.path("server", "server_08_analysis.R"),                local = TRUE)$value
  
  #source(file.path("server", "server_09_nph.R"),                     local = TRUE)$value
}

shinyApp(ui = ui, server = server
         #enableBookmarking = "url"
         )
