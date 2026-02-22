tabPanel("Preprocessing",
  tabsetPanel(

    tabPanel("Check IS",
             br(),
             sidebarLayout(
               sidebarPanel(
                 width=3,
                 
                 # Filter internal standard
                 selectizeInput("checkis_istd_dis", "Discard internal standard", choices = istd.name, multiple=TRUE),
                 
                 withBusyIndicatorUI(
                   actionButton("checkis_istd_dis_btn", "Discard", class = "btn-primary")
                 ),
                 
                 br(),
                 
                 # Imputation
                 selectInput("checkis_impute_istd_type", "Missing values imputation method", c("LoD", 
                                                                                  "Half minimum" = "HF", 
                                                                                  "min", 
                                                                                  "median", 
                                                                                  "mean")),
                 
                 withBusyIndicatorUI(
                   actionButton("checkis_impute_istd_btn", "Impute", class = "btn-primary")
                 ),
                 
                 br(),
                 
                 # Reset
                 withBusyIndicatorUI(
                   actionButton("checkis_reset_btn", "Reset")
                 ),
                 
                 br(),
                 
                 # Save
                 withBusyIndicatorUI(
                   actionButton("checkis_done_btn", "Save", class = "btn-primary")
                 ),
                 
                 br(),
                 
                 # Download
                 downloadButton('download_data_checkis', 'Download cleaned data'),
                 br()
                 
               ),
               mainPanel(
                 fluidRow(
                   column(6,
                          plotlyOutput("checkis_rsd_plot", width = "900px", height = "600px"),
                   )
                 ),
                 
                 br(),
                 br(),
                 
                 fluidRow(
                   column(6,
                          plotlyOutput("checkis_istd_plot", width = "1200px", height = "2000px")
                   )
                 ),
                 width=8
               )
             )
    ),
    
    tabPanel("Imputation",
            br(),
            sidebarLayout(
             sidebarPanel(
               width=3,

               # Remove by missing values
               selectInput("impute_filter_type", "Remove sample / feature with too many missing values", c("Sample", "Feature")),
               
               numericInput("impute_filter_by_missing_thres", 
                            "Remove sample / feature with more than this percentage of missing values (%)", 30, min = 0, max = 100),
               
               withBusyIndicatorUI(
                 actionButton("impute_filter_by_missing_btn", "Discard", class = "btn-primary")
               ),
               
               br(),
               
               # Imputation
               selectInput("impute_type", "Missing values imputation method", c("LoD", 
                                                                                "Half minimum" = "HF", 
                                                                                "min", 
                                                                                "median", 
                                                                                "mean")),
               
               withBusyIndicatorUI(
                 actionButton("impute_btn", "Impute", class = "btn-primary")
               ),
               
               br(),
               
               # Reset
               withBusyIndicatorUI(
                 actionButton("impute_reset_btn", "Reset")
               ),
               
               br(),
               
               # Save
               withBusyIndicatorUI(
                 actionButton("impute_done_btn", "Save", class = "btn-primary")
               ),
               
               br(),
               
               # Download
               downloadButton('download_data_imputed', 'Download imputed data'),
               br()
               
             ),
             mainPanel(
               fluidRow(
                 column(6,
                        tableOutput("impute_summary_table"),
                 ),
                 column(6,
                        plotlyOutput("impute_missing_top_plot", height="350px", width = "700px"),
                 )
               ),
               fluidRow(
                 column(6,
                        plotOutput("impute_missing_left_plot", height="350px", width = "650px")
                 ),
                 column(6,
                        plotlyOutput("impute_missing_bottom_plot", height="350px", width = "700px")
                 )
               ),
               width=8
             )
            )
    ),
    
    tabPanel("Filter",
            br(),
            sidebarLayout(
              sidebarPanel(
                width=3,
                
                # View Style
                selectInput("filter_type", "Filter based on", c("Samples", "Features", 
                                                                "Relative standard deviation (RSD)",
                                                                "Sample type")),
      
                # Remove by samples
                conditionalPanel(condition = "input.filter_type == 'Samples'",
                                 selectizeInput("filter_sample_dis", "Discard samples", choices=sample.name, multiple=TRUE),
                                 withBusyIndicatorUI(
                                   actionButton("filter_sample_dis_btn", "Discard", class = "btn-primary")
                                 )
                ),
      
                # Remove by features
                conditionalPanel(condition = "input.filter_type == 'Features'",
                                 selectizeInput("filter_feature_dis", "Discard features", choices=feature.name, multiple=TRUE),
                                 withBusyIndicatorUI(
                                   actionButton("filter_feature_dis_btn", "Discard", class = "btn-primary")
                                 )
                ),
                
                # Remove by RSD
                conditionalPanel(condition = "input.filter_type == 'Relative standard deviation (RSD)'",
                                 numericInput("filter_rsd_thres",
                                              "Remove features with more than this RSD in pool samples", 20, min = 0, max = 100),
                                 withBusyIndicatorUI(
                                   actionButton("filter_rsd_btn", "Discard", class = "btn-primary")
                                 )
                  
                ),

                # Remove by sample type
                conditionalPanel(condition = "input.filter_type == 'Sample type'",
                                 selectizeInput("filter_sample_type_dis", "Discard samples", choices=sample.type.name, multiple=TRUE),
                                 withBusyIndicatorUI(
                                   actionButton("filter_sample_type_dis_btn", "Discard", class = "btn-primary")
                                 )
                ),
                
                br(),
                
                selectInput("filter_color_sample_by", "Color samples by", choices = covariates, selected = cov.default),
                
                conditionalPanel(condition = "input.filter_color_sample_by == 'Highlight'",
                                 selectizeInput("filter_highlight_sample", "Highlight samples", choices=sample.name, multiple=TRUE),
                ),
                
                br(),
      
                # Reset
                withBusyIndicatorUI(
                  actionButton("filter_reset_btn", "Reset")
                ),
                
                br(),
                
                # Save
                withBusyIndicatorUI(
                  actionButton("filter_done_btn", "Save", class = "btn-primary")
                ),
                
                br(),
                
                # Download
                downloadButton('download_data_filtered', 'Download filtered data'),
                br()
      
              ),
              mainPanel(
                width=7,
                
                fluidRow(
                  column(6,
                    tableOutput("filter_summary_table")
                  ),
                  column(6,
                    plotlyOutput("filter_summary_top_plot", height="500px", width = "800px")

                  )
                ),
                fluidRow(
                  column(6,
                    plotlyOutput("filter_summary_bottom_plot", height="500px", width = "1200px")
                  )
                  
                )
              )
        
            )
    ),

    tabPanel("Normalization",
             br(),
             sidebarLayout(
               sidebarPanel(
                 width=3,
                 
                 # View Style
                 selectInput("norm_type", "Normalization method", c("Best IS" = "bestis", 
                                                                    "Lowest CV" = "low_cv", 
                                                                    "PQN" = "pqn", 
                                                                    "Nomis" = "nomis", 
                                                                    "Cubic splines" = "qspline", 
                                                                    "Loess" = "loess",
                                                                    "Sum" = "sum", 
                                                                    "Median" = "median")),
                 
                 withBusyIndicatorUI(
                   actionButton("norm_btn", "Normalize", class = "btn-primary")
                 ),
                 
                 br(),
                 
                 # Reset
                 withBusyIndicatorUI(
                   actionButton("norm_reset_btn", "Reset")
                 ),
                 
                 br(),
                 
                 # Save
                 withBusyIndicatorUI(
                   actionButton("norm_done_btn", "Save", class = "btn-primary")
                 ),
                 
                 br(),
                 
                 # Download
                 downloadButton('download_data_normed', 'Download normalized data'),
                 br()
                 
               ),
               mainPanel(
                 width=7,
                 
                 fluidRow(
                   column(6,
                          tableOutput("norm_summary_table")
                   ),
                   column(6,
                          plotlyOutput("norm_rsd_plot", height="350px", width = "350px")
                   )
                 ),
                 fluidRow(
                   column(6,
                          plotlyOutput("norm_summary_top_plot", height="500px", width = "600px")
                   ),
                   column(6,
                          plotlyOutput("norm_summary_bottom_plot", height="500px", width = "600px")
                   )
                 )                 
               )
               
             )
    )
    
  )
)
