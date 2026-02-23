eda_ui <- function(id) {
  ns <- NS(id)

  tabPanel(
    "EDA",
    tabsetPanel(

      tabPanel(
        "Import",
        import_panel_ui(ns("import"))
      ),

      tabPanel(
        "Summary",
        br(),
        sidebarLayout(
          sidebarPanel(
            width = 3,
            h4("Dataset summary"),
            helpText("Summaries can be stratified by a covariate (optional)."),
            selectInput(ns("summary_strata"), "Stratify by", choices = NULL)
          ),
          mainPanel(
            width = 7,
            dataTableOutput(ns("summary_table"))
          )
        )
      ),

      tabPanel(
        "Distribution",
        br(),
        sidebarLayout(
          sidebarPanel(
            width = 3,
            h4("Distribution plots"),
            selectInput(ns("dist_feature"), "Feature", choices = NULL),
            selectInput(ns("dist_transform"), "Transformation",
              choices = c("None", "log2", "log10", "sqrt"), selected = "None"
            ),
            selectInput(ns("dist_scale"), "Scaling",
              choices = c("None" = "none", "Auto-scale (Z-score)" = "autoscale", "Pareto" = "pareto"),
              selected = "none"
            ),
            selectInput(ns("dist_covariate"), "Box plot stratify by", choices = NULL)
            ,br()
            ,withBusyIndicatorUI(actionButton(ns("dist_apply"), "Apply and use processed data", class = "btn-primary"))
          ),
          mainPanel(
            width = 7,
            fluidRow(
              column(6, plotOutput(ns("dist_density_raw"), width = "400px", height = "280px")),
              column(6, plotOutput(ns("dist_density_trans"), width = "400px", height = "280px"))
            ),

            br(),
            br(),

            plotOutput(ns("dist_box"),  width = "800px", height = "320px")
          )
        )
      ),

      tabPanel(
        "Missing",
        br(),
        sidebarLayout(
          sidebarPanel(
            width = 3,
            h4("Missingness"),
            selectInput(ns("miss_cov1"), "Primary covariate", choices = NULL),
            selectInput(ns("miss_cov2"), "Secondary covariate", choices = NULL),
            selectInput(ns("miss_feature"), "Feature for missingness", choices = NULL)
          ),
          mainPanel(
            width = 7,
            plotOutput(ns("miss_heatmap"), height = "320px"),

            br(),
            br(),

            dataTableOutput(ns("miss_table"))
          )
        )
      ),

      tabPanel(
        "Outlier",
        br(),
        sidebarLayout(
          sidebarPanel(
            width = 3,
            h4("Outlier exploration"),
            selectInput(ns("outlier_pca_color"), "PCA color/group by", choices = NULL),
            selectInput(ns("outlier_box_feature"), "Feature for box plot", choices = NULL),
            selectInput(ns("outlier_box_group"), "Box plot group by", choices = NULL)
          ),
          mainPanel(
            width = 7,
            plotlyOutput(ns("outlier_pca"), height = "500px", width = "700px"),

            br(),
            br(),

            plotlyOutput(ns("outlier_box"), width = "800px", height = "500px")
          )
        )
      ),

      tabPanel(
        "Heatmap",
        br(),
        sidebarLayout(
          sidebarPanel(
            width = 3,
            h4("Feature heatmap"),
            selectInput(ns("heatmap_strata"), "Stratify/order samples by", choices = NULL),
            numericInput(ns("heatmap_topn"), "Top variable features (N)", value = 50, min = 5, max = 500, step = 5),
            checkboxInput(ns("heatmap_scale"), "Scale features (Z-score)", TRUE)
          ),
          mainPanel(
            width = 7,
            plotlyOutput(ns("heatmap_plot"), height = "1100px")
          )
        )
      )

    )
  )
}
