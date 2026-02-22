tabPanel("Match library",
  useShinyjs(),
  tags$style(appCSS),
  
  sidebarLayout(
    sidebarPanel( width = 4,
        
      tags$span(style="color:#72bcd4;font-size:18px", "In house library"),

      br(),
      br(),

      downloadButton("download_all_compounds", "Download all compounds"), 
      br(),
      br(),
      withBusyIndicatorUI(
        actionButton("show_all_compounds",
                     "Show all compounds",
                     class = "btn-primary")
      ),
      br(),   
      br(),   
      
      tags$span(style="color:#72bcd4;font-size:18px", "Upload"),
      
      br(),
      br(),
      
      downloadButton("download_match_library_example", "Download example"),
      
      br(),
      br(),
      
      fileInput("peak_table_input", "Peak table file (required):",
                accept = ".xlsx"
      ),
      
      br(),
      br(),    
      
      radioButtons("choose_library", "Choose library",
                   choices = c("RP library" = "RP",
                               "LIP library" = "LIP",
                               "HILIC library" = "HILIC",
                               "HILIC2 library" = "HILIC2",
                               "GC library" = "GC"),
                   
                   selected = "RP"),
      
      br(),
      br(),
      
      tags$span(style="color:#72bcd4;font-size:18px", "Map metabolite information"),
      
      br(),
      br(),    
      
      withBusyIndicatorUI(
        actionButton("match_peaklist_library_id",
                     "Standardize and map",
                     class = "btn-primary")
      ),

      br(),
      br(),    
      
      downloadButton("download_matched_table", "Download mapped peaktable")
      
    ),
   
    mainPanel(

      h4("Peak table file: "),
      helpText(" "),
      helpText("xlsx file should contain sheets named either 'POS' or 'NEG' indicating ionization mode"),
      helpText("1. If match peaktable by identity, there should be at least one column names 'Identity', which is the identity of the feature"),
      helpText("This identity should be from the column 'Library.name' from library"),
      helpText("2. If match peaktable by RT and m/z, the first three columns should be 'id', 'rt', 'mz'"),   
      
      br(),
      br(),
      dataTableOutput("match_output_tbl_met"),
      
      br(),
      br(),
      dataTableOutput("match_output_tbl_lip")      
     
    )
  )
)
