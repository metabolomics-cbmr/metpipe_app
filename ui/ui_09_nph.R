tabPanel("NPH-derivatisation",
  tabsetPanel(

    
    tabPanel("Workflow 1",
            br(),
            sidebarLayout(
             sidebarPanel(
               width=3,

               numericInput("nph1_mz", "m/z of derivatised pesudomolecular ion [M-H]-",1),
               numericInput("nph1_ppm", "ppm", 5),
               selectInput("nph1_nph", "Number of -NPH addition", c("1", "2"), selected = "1"),
               selectInput("nph1_bd", "Database", c("PubChem", "KEGG"), selected = "PubChem"),
               
               withBusyIndicatorUI(
                 actionButton("nph1_mz_btn", "Search", class = "btn-primary")
               ),   
                                
               br(),
               
               # Download
               downloadButton('download_nph1', 'Download annotation'),
               br()
               
             ),
             mainPanel(
               
               h4("Workflow 1:"),
               helpText(" "),
               tags$img(src='nph_workflow1.png', height = 300),

               dataTableOutput("nph1_summary_table")

             )
            )
    ),
    
    tabPanel("Workflow 2",
             br(),
             sidebarLayout(
               sidebarPanel(
                 width=3,
                 
                 textInput("nph2_formula", "Formula of derivatised pesudomolecular ion [M-H]-", value = ""),
                 numericInput("nph2_ppm", "ppm", 5),
                 selectInput("nph2_nph", "Number of -NPH addition", c("1", "2")),
                 
                 conditionalPanel(condition = "input.nph2_nph == '1'",
                                  selectInput("nph2_oddeven_1", "Number of O in metabolite", c("Odd", "Even"), selected = "Odd")
                                  
                 ),
                 conditionalPanel(condition = "input.nph2_nph == '2'",
                                  selectInput("nph2_oddeven_2", "Number of O in metabolite", c("Odd"), selected = "Odd")
                                  
                 ),
                 
                 selectInput("nph2_bd", "Database", c("PubChem", "KEGG"), selected = "PubChem"),
                 
                 withBusyIndicatorUI(
                   actionButton("nph2_mz_btn", "Search", class = "btn-primary")
                 ),   
                 
                 br(),
                 
                 # Download
                 downloadButton('download_nph2', 'Download annotation'),
                 br()
                 
               ),
               mainPanel(
                 
                 h4("Workflow 2:"),
                 helpText(" "),
                 tags$img(src='nph_workflow2.png', height = 400),
                 
                 dataTableOutput("nph2_summary_table")

               )
             )
    )
    
    
  )
)

