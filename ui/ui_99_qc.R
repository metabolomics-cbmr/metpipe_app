tabPanel("Quality Control",
  tabsetPanel(

    tabPanel( "Overall",  
              br(),
              sidebarLayout(
                sidebarPanel(
                  
                  
                  
                  radioButtons("ref_type", "Reference type",
                               choices = c("In-house library" = "reference",
                                           Median = "median"
                               ),
                               selected = "reference"),
                  
                  br(),
                  
                  radioButtons('format', 'Document format', c('HTML'), #'PDF', 'Word'
                               inline = TRUE),
                  
                  downloadButton("download_qc_report", "Download QC report")
                  
                ),
                
               mainPanel(
                 
                 dataTableOutput("IS_summary_table"),
                 br(),
                 br(),
                 plotlyOutput("plot4",height = "600px"),
                 br(),
                 br(),
                 plotlyOutput("IS_RT_linearity",height = "600px")
                 
               ) 
              ),
              
    ),
    
    tabPanel( "Retention time", 
              br(),
              plotlyOutput("plot1",height = "600px")
    ),
    
    tabPanel( "m/z",  
              br(),
              plotlyOutput("plot2",height = "600px")
    ),
    
    tabPanel( "Intensity",  
              br(),
              plotlyOutput("plot3",height = "600px")
    )
    
  )
)    
    