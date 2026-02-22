tabPanel("Preprocessing pipeline",
         tabsetPanel(
           
           tabPanel("Input",
                    br(),
                    sidebarLayout(
                      sidebarPanel(
                        width=3,
                        
                        tags$span(style="color:#72bcd4;font-size:18px", "General input"),
                        
                        radioButtons("inputChoice", "",
                                     c("Input" = "new.input",
                                       "Example data" = "pipeline_example"
                                     ), selected = "new.input"),
                        
                        br(),
                        br(),
                        
                        conditionalPanel(condition = sprintf("input['%s'] == 'pipeline_example'", "inputChoice"),

                                         withBusyIndicatorUI(
                                           actionButton("show_example",
                                                        "Show example",
                                                        class = "btn-primary")
                                         )
                        ),
                        
                        conditionalPanel(condition = sprintf("input['%s'] == 'new.input'", "inputChoice"),
                                         
                                          #textInput("path.mzml", "mzML path", value = "J:/CBMR/SUN-CBMR-Metabolomics/Workflow/Test_folder/Test_project/mzML/TEST_LIP_MS1/"),
                                          shinyDirButton("pip_path_mzml", "Select mzML path", "mzML path"),
                                          verbatimTextOutput("pip_out_path_mzml", placeholder = TRUE),
                                         # shinyDirButton("dir_raw", "Select directory of raw data", "Directory of raw data"),
                                         # verbatimTextOutput("dir_raw", placeholder = FALSE),
                                          radioButtons("standard.name", "Standard name",
                                                       choices = c("Yes" = TRUE,
                                                                   "No"  = FALSE
                                                       ),
                                                       selected = TRUE), 
                                          
                                          textInput("path.meta", "Metadata path", value = ""),
                                          
                                          numericInput("pip_rt_tolerance", "RT tolerance", 0.2, min = 0, max = 1),
                                          numericInput("pip_mz_tolerance", "m/z tolerance", 0.01, min = 0, max = 0.1),
                                          
                                          textInput("type.use.to.optimize", "Sample type to use for optimizing XCMS parameters", value = "PO"),
                                          textInput("po.sample.to.use", "Sample type to use for evaluating normalization", value = "PO"),
                                          
                                          tags$span(style="color:#72bcd4;font-size:18px", "Other input (optional)"),
                                          
                                          textInput("method", "Data acquisition method", value = ""),
                                          textInput("path.result", "Result path", value = ""),
                                          textInput("sample.pattern", "Sample pattern", value = ".mzML"),
                                          textInput("path.lib", "Library path", value = ""),
                                          textInput("path.lib.is", "Internal standard path", value = ""),
                                          
                                          
                                          withBusyIndicatorUI(
                                            actionButton("input_btn", "Start", class = "btn-primary")
                                          ),
                                          
                                          br()
                        )
                        
                      ),
                      mainPanel(
                        fluidPage(
                          htmlOutput('workflow_markdown')
                        ),
                        width=8
                      )
                    )
           ),
           
           tabPanel("Preprocessing_IS",
                    br(),
                    sidebarLayout(
                      sidebarPanel(
                        width=3,
                        
                        numericInput("mzmine.min.peaks.in.row.pos", 
                                     "Minimum peaks in a row", 5, min = 0, max = 1000),
                        
                        withBusyIndicatorUI(
                          actionButton("Preprocessing_IS_btn", "Start", class = "btn-primary")
                        ),
                        
                        br()
                        
                      ),
                      mainPanel(
                        fluidPage(
                          htmlOutput('Preprocessing_IS_markdown')
                        ),
                        width=8
                      )
                    )
           ),

           tabPanel("QC_IS",
                    br(),
                    sidebarLayout(
                      sidebarPanel(
                        width=3,
                        
                        radioButtons("reference.type", "Reference type",
                                     choices = c("Reference" = "reference",
                                                 "Median"  = "median"
                                     ),
                                     selected = "reference"), 
                        
                        numericInput("figure_height", "Figure height", 900, min = 0, max = 5000),
                        
                        withBusyIndicatorUI(
                          actionButton("QC_IS_btn", "Start", class = "btn-primary")
                        ),
                        
                        br()
                        
                      ),
                      mainPanel(
                        fluidPage(
                          htmlOutput('QC_IS_markdown')
                        ),
                        width=8
                      )
                    )
           ),
           
           tabPanel("Preprocessing",
                    br(),
                    sidebarLayout(
                      sidebarPanel(
                        width=3,
                        
                        numericInput("mzmine.min.peaks.in.row.pos.2", 
                                     "Minimum peaks in a row", 5, min = 0, max = 1000),
                        
                        radioButtons("precursor.include", "Include precursor",
                                     choices = c("Yes" = TRUE,
                                                 "No"  = FALSE
                                     ),
                                     selected = FALSE), 
                        
                        withBusyIndicatorUI(
                          actionButton("Preprocessing_btn", "Start", class = "btn-primary")
                        ),
                        
                        br()
                        
                      ),
                      mainPanel(
                        fluidPage(
                          htmlOutput('Preprocessing_markdown')
                        ),
                        width=8
                      )
                    )
           ),
           
           tabPanel("Clean_peaktable",
                    br(),
                    sidebarLayout(
                      sidebarPanel(
                        width=3,
                        
                        withBusyIndicatorUI(
                          actionButton("Clean_peaktable_btn", "Start", class = "btn-primary")
                        ),
                        
                        br()
                        
                      ),
                      mainPanel(
                        fluidPage(
                          htmlOutput('Clean_peaktable_markdown')
                        ),
                        width=8
                      )
                    )
           ),
           
           tabPanel("Normalization_comparison",
                    br(),
                    sidebarLayout(
                      sidebarPanel(
                        width=3,
                        
                        withBusyIndicatorUI(
                          actionButton("Normalization_comparison_btn", "Start", class = "btn-primary")
                        ),
                        
                        br()
                        
                      ),
                      mainPanel(
                        fluidPage(
                          htmlOutput('Normalization_comparison_markdown')
                        ),
                        width=8
                      )
                    )
           ),
           
           tabPanel("Merge_and_map_names",
                    br(),
                    sidebarLayout(
                      sidebarPanel(
                        width=3,
                        
                        withBusyIndicatorUI(
                          actionButton("Merge_and_map_names_btn", "Start", class = "btn-primary")
                        ),
                        
                        br()
                        
                      ),
                      mainPanel(
                        fluidPage(
                          htmlOutput('Merge_and_map_names_markdown')
                        ),
                        width=8
                      )
                    )
           )
           
           
         )
)
