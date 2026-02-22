tabPanel("PLS",
  tabsetPanel(

    tabPanel("OPLSDA",
            br(),
            sidebarLayout(
              sidebarPanel(
                width=3,
                
                br(),  

                selectInput("dr_oplsda_by", "Build OPLSDA on", choices = covariates),
                withBusyIndicatorUI(
                  actionButton("dr_oplsda_by_btn", "Build", class = "btn-primary") ),
                
                conditionalPanel(condition = "input.filter_color_sample_by == 'Highlight'",
                                 selectizeInput("filter_highlight_sample", "Highlight samples", choices=sample.name, multiple=TRUE),
                ),
                
                selectInput("dr_color_sample_by", "Color samples by", choices = covariates, selected = cov.default),
                
                conditionalPanel(condition = "input.filter_color_sample_by == 'Highlight'",
                                 selectizeInput("filter_highlight_sample", "Highlight samples", choices=sample.name, multiple=TRUE),
                ),
                
                br(),
      
              ),
              mainPanel(
                width=7,
                
                fluidRow(
                  column(5,
                    tableOutput("dr_summary_table")
                  ),
                  column(6,
                    plotlyOutput("dr_oplsda_top_plot", height="350px")

                  )
                )
                # fluidRow(
                #   column(12,
                #     plotlyOutput("filter_summary_bottom_plot", height="350px")
                #   )
                #   
                # )
              )
        
            )

    )
    
  )
)
