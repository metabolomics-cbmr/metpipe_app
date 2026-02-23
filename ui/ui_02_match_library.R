match_library_ui <- function(id) {
  ns <- NS(id)

  tabPanel("Match library",
    useShinyjs(),
    tags$style(appCSS),
    
    sidebarLayout(
      sidebarPanel( width = 4,
          
        tags$span(style="color:#72bcd4;font-size:18px", "In house library"),

        br(),
        br(),    

        downloadButton(ns("download_rp_library"), "Download RP library"),
        br(),   
        br(),  
        downloadButton(ns("download_hilic_library"), "Download HILIC library"),
        br(),   
        br(), 
        downloadButton(ns("download_hilic2_library"), "Download HILIC2 library"),
        br(),   
        br(),  
        downloadButton(ns("download_lip_library"), "Download LIP library"),
        br(),   
        br(),  
        downloadButton(ns("download_gc_library"), "Download GC library"),
        
        br(),
        br(),    

        downloadButton(ns("download_all_compounds"), "Download all compounds"), 
        br(),
        br(),
        withBusyIndicatorUI(
          actionButton(ns("show_all_compounds"),
                       "Show all compounds",
                       class = "btn-primary")
        ),
        br(),   
        br(),   
        
        tags$span(style="color:#72bcd4;font-size:18px", "Upload"),
        
        br(),
        br(),
        
        downloadButton(ns("download_match_library_example"), "Download example"),
        
        br(),
        br(),
        
        fileInput(ns("peak_table_input"), "Peak table file (required):",
                  accept = ".xlsx"
        ),
        
        br(),
        br(),    
        
        radioButtons(ns("choose_library"), "Choose library",
                     choices = c("RP library" = "RP",
                                 "LIP library" = "LIP",
                                 "HILIC library" = "HILIC",
                                 "HILIC2 library" = "HILIC2",
                                 "GC library" = "GC"),
                     
                     selected = "RP"),
        
        br(),
        br(),
        
        tags$span(style="color:#72bcd4;font-size:18px", "Match library by identity"),
        
        br(),
        br(),    
        
        withBusyIndicatorUI(
          actionButton(ns("match_peaklist_library_id"),
                       "Match peaktable with library by identity",
                       class = "btn-primary")
        ),

        br(),
        br(),    
        
        tags$span(style="color:#72bcd4;font-size:18px", "Match library by rt, mz"),
        br(),
        br(),    
        numericInput(ns("rt_tolerance"), "RT tolerance", 0.1, min = 0, max = 10),
        numericInput(ns("mz_tolerance"), "m/z tolerance", 0.01, min = 0, max = 10),
        
        withBusyIndicatorUI(
          actionButton(ns("match_peaklist_library_rtmz"),
                       "Match peaktable with library by RT and m/z",
                       class = "btn-primary")
        ),
        
        br(),  
        br(),
        
        downloadButton(ns("download_matched_table"), "Download matched peak table")
        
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
        dataTableOutput(ns("match_output_tbl_met")),
        
        br(),
        br(),
        dataTableOutput(ns("match_output_tbl_lip"))      
       
      )
    )
  )
}
