tabPanel("Calibration",

  sidebarLayout(
    sidebarPanel( width = 4,
      tags$span(style="color:#72bcd4;font-size:18px", "Upload"),
      
      br(),
      br(),    
      
      downloadButton("download_calibration_example", "Download example"),
      
      br(),
      br(),
      
      fileInput("calibration_input", "Calibration curve file (required):",
                accept = ".xlsx"
      ),
    
      br(),
      
      tags$span(style="color:#72bcd4;font-size:18px", "Set dilution parameters"),
      
      br(),    
      br(),   
      
      radioButtons("norm.is", "Normalize with internal standards",
                   choices = c("Yes" = TRUE,
                               "No"  = FALSE
                   ),
                   selected = TRUE), 
      
      sliderInput("dilution_nr", label = "Number of dilutions", min = 1, max = 30, value = 10),
      
      br(),

      tags$span(style="color:#72bcd4;font-size:18px", "Calculate calibration curve"),
      
      br(),    
      br(), 
      
      withBusyIndicatorUI(
        actionButton("calc_calib_curve",
                     "Calculate",
                     class = "btn-primary")
      ),
      
      br(),
      
      selectizeInput("check_calib_curve", "Check calibration curve", choices = calib.name, multiple = FALSE),
      selectizeInput("choose_is", "Choose normalizer", choices = is.name, multiple = FALSE),
      numericInput("smooth_k", "Smooth parameter", NULL, min = 1, max = 100),
      
      br(),
      
      tags$span(style="color:#72bcd4;font-size:18px", "Calculate concentrations"),
      
      br(),    
      br(), 

      fileInput("peak_calib_input", "Peak table file:",
                accept = ".xlsx"
      ),
      
      withBusyIndicatorUI(
        actionButton("calc_concentrations",
                     "Calculate",
                     class = "btn-primary")
      ),
      
      br(),
      
      downloadButton("download_peak_concentrations", "Download peak concentrations")
      
    ),
   
    mainPanel(

      h4("Calibration curve file: "),
      helpText(" "),
      helpText("1. The first four columns in the xlsx file should be  - id, mz, rt, identity"),
      helpText("2. Samples should be arranged by increasing concentrations"),
      helpText("3. Technical replicates should be next to each other"),
      
      br(),
     
      h4("Peak table file: "),
      helpText(" "),
      helpText("1. The first four columns in the xlsx file should be  - id, mz, rt, identity"),
      helpText("2. Samples should start at 8th column"),
      
      br(),
      
      h4("Smooth parameter: "),
      helpText(" "),
      helpText("Decrease the number to make the curve more smooth"),
      
      br(),

      fluidRow(
        # column(6,
        #        plotlyOutput("calib_curve_plotly", height="400px")
        # ),
        column(6,
               plotOutput("calib_curve_plot", height="800px", width="1500px",
                           click = "plot1_click",
                           brush = brushOpts(
                           id = "plot1_brush"
                            )
               ),
               actionButton("exclude_toggle", "Toggle points"),
               actionButton("exclude_reset", "Reset")
        )
      ),
      
      dataTableOutput("peak_concentrations_table")
      
    )
  )
)
