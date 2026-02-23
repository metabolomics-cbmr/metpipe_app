intro_ui <- function(id) {
  ns <- NS(id)

  tabPanel(
    "Home",
    fluidPage(
      div(
        class = "jumbotron",
        h1("Data Explorer"),
        p("Workflow for metabolomics/lipidomics post processing, data exploration and analysis"),
        

        br(),
        br(),
        br(),
        
        tags$hr(),
        p("Companion Shiny app for the metpipe R package."),
        h4("Modules overview"),
        tags$ul(
          tags$li("Randomization: upload sample list, set QC blocks, generate plate-ready layouts."),
          tags$li("Metabolite mapping: map features to metabolite information using refmet."),
          tags$li("RT mapping: align retention times across batches/LC methods."),
          #tags$li("Calibration: build and apply calibration curves."),
          tags$li("Preprocessing: impute, filter, normalize, and download cleaned data."),
          tags$li("EDA: explore data quality, distributions, identify outliers, and visualize missing data.")

        )
      )
    )
  )
}
