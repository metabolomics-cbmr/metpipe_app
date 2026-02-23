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

# rsconnect::deployApp("H:/Documents/CBMR_workflow/metpipe_app")

#rsconnect::setAccountInfo(name='', token='', secret='')
#rsconnect::configureApp("metpipe_app", size="large")

options(shiny.maxRequestSize = 30 * 1024^2)

source(file.path("utils", "helpers.R"), local = FALSE)
source(file.path("utils", "server_util.R"), local = FALSE)

modules <- list(
  list(id = "intro", ui = file.path("ui", "ui_00_intro.R"), server = file.path("server", "server_00_intro.R"), ui_fn = "intro_ui", server_fn = "intro_server"),
  list(id = "randomization", ui = file.path("ui", "ui_01_01_randomization.R"), server = file.path("server", "server_01_01_randomization.R"), ui_fn = "randomization_ui", server_fn = "randomization_server"),
  list(id = "map_met_info", ui = file.path("ui", "ui_02_map_met_info.R"), server = file.path("server", "server_02_map_met_info.R"), ui_fn = "map_met_info_ui", server_fn = "map_met_info_server"),
  list(id = "rt_mapping", ui = file.path("ui", "ui_03_rt_mapping.R"), server = file.path("server", "server_03_rt_mapping.R"), ui_fn = "rt_mapping_ui", server_fn = "rt_mapping_server"),
  #list(id = "calibration", ui = file.path("ui", "ui_04_calibration.R"), server = file.path("server", "server_04_calibration.R"), ui_fn = "calibration_ui", server_fn = "calibration_server"),
  list(id = "preprocess", ui = file.path("ui", "ui_07_preprocess.R"), server = file.path("server", "server_07_preprocess.R"), ui_fn = "preprocess_ui", server_fn = "preprocess_server"),
  list(id = "eda", ui = file.path("ui", "ui_10_eda.R"), server = file.path("server", "server_10_eda.R"), ui_fn = "eda_ui", server_fn = "eda_server")
)

source_files <- function(paths) {
  lapply(paths, function(path) source(path, local = FALSE))
}

# Always source import module for nested use inside preprocessing
module_paths <- unique(c(
  file.path("ui", "ui_06_import.R"),
  file.path("server", "server_06_import.R"),
  unlist(lapply(modules, function(m) c(m$ui, m$server)))
))
source_files(module_paths)

ui <- function(request) {
  tab_builders <- lapply(modules, function(m) get(m$ui_fn, mode = "function")(m$id))
  navbar_args <- c(
    list(title = "metpipe", fluid = TRUE, theme = "flatly.css"),
    tab_builders
  )

  do.call(navbarPage, navbar_args)
}

server <- function(input, output, session) {
  session$onSessionEnded(function() stopApp())

  lapply(modules, function(m) get(m$server_fn, mode = "function")(m$id))
}

shinyApp(
  ui = ui,
  server = server
  # enableBookmarking = "url"
)
