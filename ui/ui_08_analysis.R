tabPanel("Preprocessing",
  tabsetPanel(

    tabPanel("Imputation",
            br(),
            sidebarLayout(
             sidebarPanel(
               width=3,

               # Remove by missing values
               selectInput("impute_filter_type", "Remove sample/feature with too many missing values", c("Samples", "Features")),
               
               conditionalPanel(condition = "input.impute_filter_type == 'Features'",
                                numericInput("impute_filter_by_missing_feature_thres", 
                                             "Remove features with more than this percentage of missing values (%)", 30, min = 0, max = 100),
                                withBusyIndicatorUI(
                                  actionButton("impute_filter_by_missing_feature_btn", "Discard", class = "btn-primary")
                                )
               ),
               
               conditionalPanel(condition = "input.impute_filter_type == 'Samples'",
                                numericInput("impute_filter_by_missing_sample_thres", 
                                             "Remove samples with more than this percentage of missing values (%)", 30, min = 0, max = 100),
                                withBusyIndicatorUI(
                                  actionButton("impute_filter_by_missing_sample_btn", "Discard", class = "btn-primary")
                                )
               ),
               
               br(),
               
               # Imputation
               selectInput("impute_type", "Missing values imputation method", c("LoD", "Half minimum", "min", "median", "mean")),
               
               conditionalPanel(condition = "input.impute_type == 'LoD'",
                                withBusyIndicatorUI(
                                  actionButton("impute_lod_btn", "Impute", class = "btn-primary")
                                )
               ),
               conditionalPanel(condition = "input.impute_type == 'Half minimum'",
                                withBusyIndicatorUI(
                                  actionButton("impute_hf_btn", "Impute", class = "btn-primary")
                                )
               ),
               conditionalPanel(condition = "input.impute_type == 'min'",
                                withBusyIndicatorUI(
                                  actionButton("impute_min_btn", "Impute", class = "btn-primary")
                                )
               ),
               conditionalPanel(condition = "input.impute_type == 'median'",
                                withBusyIndicatorUI(
                                  actionButton("impute_median_btn", "Impute", class = "btn-primary")
                                )
               ),
               conditionalPanel(condition = "input.impute_type == 'mean'",
                                withBusyIndicatorUI(
                                  actionButton("impute_mean_btn", "Impute", class = "btn-primary")
                                )
               ),
               
               br(),
               
               # Reset
               withBusyIndicatorUI(
                 actionButton("impute_reset_btn", "Reset")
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
                        plotOutput("impute_missing_left_plot", height="350px")
                 ),
                 column(6,
                        plotlyOutput("impute_missing_top_plot", height="350px"),
                        plotlyOutput("impute_missing_bottom_plot", height="350px")
                 )
               ),
               width=7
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
                
                # Download
                downloadButton('download_data_filtered', 'Download filtered data'),
                br()
      
              ),
              mainPanel(
                width=7,
                
                fluidRow(
                  column(5,
                    tableOutput("filter_summary_table")
                  ),
                  column(6,
                    plotlyOutput("filter_summary_top_plot", height="350px")

                  )
                ),
                fluidRow(
                  column(12,
                    plotlyOutput("filter_summary_bottom_plot", height="350px")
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
                 selectInput("norm_type", "Normalization method", c("Best IS", "Lowest CV", "PQN", 
                                                                    "Nomis", "Cubic splines", "Loess",
                                                                    "Sum", "Median")),
                 
                 conditionalPanel(condition = "input.norm_type == 'Best IS'",
                                  withBusyIndicatorUI(
                                    actionButton("norm_bestis_btn", "Normalize", class = "btn-primary")
                                  )
                 ),
                 conditionalPanel(condition = "input.norm_type == 'Lowest CV'",
                                  withBusyIndicatorUI(
                                    actionButton("norm_low_cv_btn", "Normalize", class = "btn-primary")
                                  )
                 ),
                 conditionalPanel(condition = "input.norm_type == 'PQN'",
                                  withBusyIndicatorUI(
                                    actionButton("norm_pqn_btn", "Normalize", class = "btn-primary")
                                  )
                 ),
                 conditionalPanel(condition = "input.norm_type == 'Nomis'",
                                  withBusyIndicatorUI(
                                    actionButton("norm_nomis_btn", "Normalize", class = "btn-primary")
                                  )
                 ),
                 conditionalPanel(condition = "input.norm_type == 'Cubic splines'",
                                  withBusyIndicatorUI(
                                    actionButton("norm_qspline_btn", "Normalize", class = "btn-primary")
                                  )
                 ),
                 conditionalPanel(condition = "input.norm_type == 'Loess'",
                                  withBusyIndicatorUI(
                                    actionButton("norm_loess_btn", "Normalize", class = "btn-primary")
                                  )
                 ),
                 conditionalPanel(condition = "input.norm_type == 'Sum'",
                                  withBusyIndicatorUI(
                                    actionButton("norm_sum_btn", "Normalize", class = "btn-primary")
                                  )
                 ),
                 conditionalPanel(condition = "input.norm_type == 'Median'",
                                  withBusyIndicatorUI(
                                    actionButton("norm_median_btn", "Normalize", class = "btn-primary")
                                  )
                 ),
                 
                 
                 br(),
                 
                 # Reset
                 withBusyIndicatorUI(
                   actionButton("norm_reset_btn", "Reset")
                 ),
                 
                 br(),
                 
                 # Download
                 downloadButton('download_data_normed', 'Download normalized data'),
                 br()
                 
               ),
               mainPanel(
                 width=7,
                 
                 fluidRow(
                   column(5,
                          tableOutput("norm_summary_table")
                   ),
                   column(5,
                          plotlyOutput("norm_rsd_plot", height="350px")
                   )
                 ),
                 fluidRow(
                   column(7,
                          plotlyOutput("norm_summary_top_plot", height="350px")
                   )
                 ),
                 fluidRow(
                   column(7,
                          plotlyOutput("norm_summary_bottom_plot", height="350px")
                   )
                 )                  
               )
               
             )
    )
    
  )
)
