tabPanel("RT mapping",

  sidebarLayout(
    sidebarPanel( width = 3,
      tags$span(style="color:#72bcd4;font-size:18px", "Upload"),
      
      br(),
      br(),    
      
      downloadButton("download_rt_mapping_example", "Download example"),
      
      br(),
      br(),
      
      fileInput("rt_mapping_input", "Retention time mappping file (required):",
                accept = ".xlsx"
      ),
    
      br(),
      br(),
      
      tags$span(style="color:#72bcd4;font-size:18px", "Calculate RT mapping"),
      
      br(),
      br(),
      
      radioButtons("rt_mapping_method", "Choose curve type",
                   choices = c("Linear"         = "linear",
                               "Non-linear"     = "cubic"
                   ),
                   selected = "cubic"), 
      
      #numericInput("corr_thres", "Correlation threshold", 0.5, min = 0, max = 1),
      #numericInput("mz_tolerance_rtm", "m/z tolerance", 0.01, min = 0, max = 1),
      textInput("rt_unit", "Unit of retention time", value = "min"),
      
      br(),    
      br(), 
      
      withBusyIndicatorUI(
        actionButton("calc_rt_pairs",
                     "Calculate retention time pairs",
                     class = "btn-primary")
      ),
      
      br(),
      br(),
      
      withBusyIndicatorUI(
        actionButton("calc_rt_mapping",
                     "Calculate RT mapping",
                     class = "btn-primary")
      ),
      
      br(),
      
      downloadButton("download_rt_mapping", "Download RT mapping")
      
    ),
   
    mainPanel(

      h4("Retention time mappping file: "),
      helpText(" "),
      helpText("Consist of 2 sheets (Method 1) or 3 sheets (Method 2)"),
      helpText("Method 1:"),
      helpText("- Sheet 1: two columns of retention time from analytical method a and b, columm 'Identity' is optional"),
      helpText("- Sheet 2: one column of retention time to predict from analytical method a, columm 'Identity' is optional"),
      helpText("Retention time in analytical method b will be predicted"),
      helpText(" "),
      helpText("Method 2:"),
      helpText("- Sheet 1: peaktable from analytical method a, the first 3 columns are - retention time, m/z, identity. Samples start from 4th column"),
      helpText("- Sheet 2: peaktable from analytical method b, same format as Sheet 1"),
      helpText("- Sheet 3: one column of retention time to predict from analytical method a, columm 'Identity' is optional"),
      helpText("Retention time pairs from analytical method a and b will be selected based on m/z difference and correlation"),
      helpText("Then using the RT pairs as reference, retention time in analytical method b will be predicted"),
      
      br(),

      fluidRow(
        column(8,
               
               br(),
               br(),
               br(),
               br(),
               br(),
               br(),
               
               plotlyOutput("rt_mapping_plotly", height="600px", width="800px"),

        )
      ),
      
      br(),
      
      fluidRow(

         verbatimTextOutput("selection_rtm"),
         actionButton("delete_rtm","Delete", style = "display:inline-block;"),
         actionButton("clear_rtm","Clear", style = "display:inline-block;"),
         actionButton("reset_rtm","Reset", style = "display:inline-block;")

      ),
      
      br(),
      
      dataTableOutput("rt_mapping_table")
      
    )
  )
)
