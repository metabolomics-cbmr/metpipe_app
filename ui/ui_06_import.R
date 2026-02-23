import_panel_ui <- function(id) {
  ns <- NS(id)

  sidebarLayout(
    sidebarPanel(
      width = 3,
      tags$span(style = "color:#72bcd4", "Upload data files"),

      br(),
      br(),

      downloadButton(ns("download_preprocess_example"), "Download example"),

      br(),
      br(),

      radioButtons(ns("uploadChoice"), "",
        c(
          "Data files" = "data.files",
          "Example data" = "example"
        ), selected = "data.files"
      ),

      conditionalPanel(condition = sprintf("input['%s'] == 'example'", ns("uploadChoice")),
        selectInput(ns("example_data"), "Example dataset",
          c(
            "Simulated dataset" = "toy"
          )
        ),
        withBusyIndicatorUI(
          actionButton(ns("upload_example"),
            "Upload",
            class = "btn-primary"
          )
        )
      ),

      conditionalPanel(condition = sprintf("input['%s'] == 'data.files'", ns("uploadChoice")),
        fileInput(ns("peaks"), "Peaks file (required):",
          accept = c(
            "xlsx",
            "text/csv",
            "text/comma-separated-values",
            "text/tab-separated-values",
            "text/plain",
            ".csv",
            ".tsv"
          )
        ),
        fileInput(ns("design"), "Study design file (optional):",
          accept = c(
            "xlsx",
            "text/csv",
            "text/comma-separated-values",
            "text/tab-separated-values",
            "text/plain",
            ".csv",
            ".tsv"
          )
        ),

        radioButtons(ns("sep.datafiles"), "Separator",
          choices = c(Tab = "\t",
            Comma = ",",
            Semicolon = ";"
          ),
          selected = ";"
        ),
        withBusyIndicatorUI(
          actionButton(ns("upload_DataFiles"),
            "Upload",
            class = "btn-primary"
          )
        )
      )
    ),

    mainPanel(
      width = 7,

      h3("Data import"),
      helpText("This module allows you to upload your data files for preprocessing or EDA."),

      br(),

      conditionalPanel(condition = sprintf("input['%s'] === 'example'", ns("uploadChoice")),
        conditionalPanel(condition = sprintf("input['%s'] == 'toy'", ns("example_data")),
          h4("Example dataset"),
          h5("")
        )

      ),

      conditionalPanel(condition = sprintf("input['%s'] === 'data.files'", ns("uploadChoice")),

        helpText("Peaks file (feature x samples):"),
        helpText("1. First column: 'Identity' (metabolite name or ID)."),
        helpText("2. Remaining columns: sample intensities; headers must match sample names."),
        helpText("3. If internal standards (IS) are included, their 'Identity' should start with two digits followed by a dot (e.g., '01.IS1')."),
        
        br(),

        helpText("Study design file (optional): "),
        tags$img(src = 'study_design.png', height = 169, width = 449),
        br(),
        helpText("csv or xlsx files containing information about samples"),
        helpText("1. The column name for sample name should be 'Sample.name'"),
        helpText("2. Column 'Sample.type' and 'Batch' should be included to indicate the sample type and batch information"),

        br(),
        uiOutput(ns("upload_summary"))

      )
    )
  )
}

import_ui <- function(id) {
  tabPanel("Upload",
    import_panel_ui(id)
  )
}
