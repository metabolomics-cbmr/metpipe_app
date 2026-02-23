calibration_ui <- function(id) {
  ns <- NS(id)

  tabPanel("Calibration",

    sidebarLayout(
      sidebarPanel( width = 3,
        tags$span(style="color:#72bcd4;font-size:18px", "Upload"),
        
        br(),
        br(),    
        
        downloadButton(ns("download_calibration_example"), "Download example"),
        
        br(),
        br(),
        
        fileInput(ns("calibration_input"), "Calibration curve file (required):",
                  accept = ".xlsx"
        ),
      
        br(),
        
        tags$span(style="color:#72bcd4;font-size:18px", "Set dilution parameters"),
        
        br(),    
        br(),   
        
        radioButtons(ns("norm.is"), "Normalize with internal standards",
                     choices = c("Yes" = TRUE,
                                 "No"  = FALSE
                     ),
                     selected = TRUE), 
        
        sliderInput(ns("dilution_nr"), label = "Number of dilutions", min = 1, max = 30, value = 10),
        textInput(ns("cont_unit"), "Unit of concentration", value = ""),
        
        br(),

        tags$span(style="color:#72bcd4;font-size:18px", "Calculate calibration curve"),
        
        br(),    
        br(), 
        
        withBusyIndicatorUI(
          actionButton(ns("calc_calib_curve"),
                       "Calculate",
                       class = "btn-primary")
        ),
        
        br(),
        
        selectInput(ns("calib_model_type"), "Model type",
                    choices = c("Linear" = "linear",
                                "Quadratic" = "quadratic",
                                "Log-Log" = "log_log",
                                "GAM (smooth)" = "gam"),
                    selected = "gam"),

        selectInput(ns("calib_weight_type"), "Weighting",
                    choices = c("None" = "none",
                                "1/x" = "w1x",
                                "1/x^2" = "w1x2"),
                    selected = "none"),

        selectizeInput(ns("check_calib_curve"), "Check calibration curve", choices = calib.name, multiple = FALSE),
        selectizeInput(ns("choose_is"), "Choose normalizer", choices = is.name, multiple = FALSE),
        
        br(),
        
        tags$span(style="color:#72bcd4;font-size:18px", "Calculate concentrations"),
        
        br(),    
        br(), 

        fileInput(ns("peak_calib_input"), "Peak table file:",
                  accept = ".xlsx"
        ),
        
        radioButtons(ns("norm.is_new"), "Normalize with internal standards",
                     choices = c("Yes" = TRUE,
                                 "No"  = FALSE
                     ),
                     selected = TRUE), 
        
        withBusyIndicatorUI(
          actionButton(ns("calc_concentrations"),
                       "Calculate",
                       class = "btn-primary")
        ),
        
        br(),
        
        downloadButton(ns("download_peak_concentrations"), "Download peak concentrations")
        
      ),
     
      mainPanel(

        h4("Calibration curve file: "),
        helpText(" "),
        helpText("1. Consist of two sheet: first sheet, intensities of calibration curve "),
        helpText("First sheet, intensities of calibration curve"),
        helpText("Second sheet, concentrations of calibration curve"),
        helpText("2. Names of internal standards should start with 'IS_'") ,
        helpText("3. Samples should be arranged by increasing concentrations"),
        helpText("4. Technical replicates should be next to each other"),
        helpText("5. If intensities of calibration curve is 0, replace it with 0.01"),
        br(),
       
        h4("Peak table file: "),
        helpText(" "),
        helpText("1. The same format as the first sheet in calibration curve file"),

        br(),
        
        h4("Smooth parameter: "),
        helpText(" "),
        helpText("Decrease the number to make the curve more smooth"),
        
        br(),

        fluidRow(
          column(8,
                 
                 br(),
                 br(),
                 br(),
                 br(),
                 br(),
                 br(),
                 
                 plotlyOutput(ns("calib_curve_plotly"), height="400px", width="600px"),

          ),
          br(),
          column(4,
            dataTableOutput(ns("deviance_table"))
          )
          
        ),
        
        br(),
        
        fluidRow(

           verbatimTextOutput(ns("selection")),
           actionButton(ns("delete"),"Delete", style = "display:inline-block;"),
           actionButton(ns("clear"),"Clear", style = "display:inline-block;"),
           actionButton(ns("reset"),"Reset", style = "display:inline-block;"),
           actionButton(ns("force_select"),"Select as normalizer", style = "display:inline-block;")
               
        ),
        
        br(),
        
        withBusyIndicatorUI(
          
          actionButton(ns("save_cali"),"Save", style = "display:inline-block;",
                       class = "btn-primary")
        ),
        
        br(),
        dataTableOutput(ns("peak_concentrations_table"))
        
      )
    )
  )
}
