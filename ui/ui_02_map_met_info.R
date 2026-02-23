map_met_info_ui <- function(id) {
  ns <- NS(id)
  tabPanel("Metabolite mapping",
    useShinyjs(),
    tags$style(appCSS),
    
    sidebarLayout(
      sidebarPanel( width = 4,
        tags$span(style="color:#72bcd4;font-size:18px", "Upload"),

        br(),
        br(),

        downloadButton(ns("download_met_map_example"), "Download example"),

        br(),
        br(),

        fileInput(ns("met_list_input"), "Metabolite list (.xlsx)", accept = ".xlsx"),

        selectInput(ns("met_name_col"), "Column with metabolite names", choices = NULL),

        br(),

        withBusyIndicatorUI(
          actionButton(ns("map_met_info"),
                       "Standardize and map",
                       class = "btn-primary")
        ),

        br(),
        br(),

        downloadButton(ns("download_mapped_met"), "Download mapped list")

      ),
     
      mainPanel(

        h3("Metabolite mapping"),
        helpText("This module standardizes metabolite names and maps to RefMet identifiers and classes when possible."),

        br(),

        h4("Upload"),
        helpText("Upload an .xlsx file with a metabolite name column. Select the name column, then map to RefMet."),
        helpText("All other columns are preserved; output adds standardized name and RefMet identifiers/classes when available."),
        br(),
        br(),
        br(),
        dataTableOutput(ns("met_map_table"))
       
      )
    )
  )
}
