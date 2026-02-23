rt_mapping_ui <- function(id) {
  ns <- NS(id)

  tabPanel("RT mapping",

    sidebarLayout(
      sidebarPanel( width = 3,
        tags$span(style="color:#72bcd4;font-size:18px", "Upload"),
        
        br(),
        br(),    
        
        downloadButton(ns("download_rt_mapping_example"), "Download example"),
        
        br(),
        br(),
        
        fileInput(ns("rt_mapping_input"), "Retention time mappping file (required):",
                  accept = ".xlsx"
        ),
      
        br(),
        br(),
        
        tags$span(style="color:#72bcd4;font-size:18px", "Calculate RT mapping"),
        
        br(),
        br(),
        
        radioButtons(ns("rt_mapping_method"), "Choose curve type",
                     choices = c("Linear"                = "linear",
                                 "Non-linear (cubic)"    = "cubic",
                                 "GAM (smooth spline)"   = "gam"
                     ),
                     selected = "cubic"), 
        
        #numericInput(ns("corr_thres"), "Correlation threshold", 0.5, min = 0, max = 1),
        #numericInput(ns("mz_tolerance_rtm"), "m/z tolerance", 0.01, min = 0, max = 1),
        textInput(ns("rt_unit"), "Unit of retention time", value = "min"),
        
        br(),    
        br(), 
        
        withBusyIndicatorUI(
          actionButton(ns("calc_rt_mapping"),
                       "Calculate RT mapping",
                       class = "btn-primary")
        ),
        
        br(),
        
        downloadButton(ns("download_rt_mapping"), "Download RT mapping")
        
      ),
     
      mainPanel(

        h3("RT mapping"),
        helpText("This module allows you to fit a curve to map retention times from one batch to another, or from one LC method to another, based on a set of known RT pairs."),


        h4("Retention time mapping file: "),
        helpText("Single-sheet Excel: first column = RT old, second column = RT new. Any additional columns are kept in the output."),
        helpText("Rows with both RT old and RT new are used to fit the mapping curve."),
        helpText("Rows with missing RT new (but present RT old) are predicted; predicted rows are flagged."),

        helpText("Use box/lasso select on the plot to choose points, then click 'Remove selected pairs' to refit without them. 'Reset pairs' restores all points."),
        
        br(),

        fluidRow(
           column(8,
                 
             br(),
             br(),
             br(),
             br(),
             br(),
             br(),

             fluidRow(
               column(6, actionButton(ns("remove_pairs"), "Remove selected pairs", class = "btn-warning")),
               column(6, actionButton(ns("reset_pairs"), "Reset pairs", class = "btn-default"))
             ),
             br(),
                 
             plotlyOutput(ns("rt_mapping_plotly"), height="600px", width="800px"),

           )
         ),

         br(),
        
        dataTableOutput(ns("rt_mapping_table"))
        
      )
    )
  )
}
