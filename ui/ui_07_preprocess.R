preprocess_ui <- function(id) {
  ns <- NS(id)

  tabPanel(
    "Preprocessing",
    tabsetPanel(

      tabPanel(
        "Import",
        import_panel_ui(ns("import"))
      ),

      tabPanel(
        "Check IS",
        br(),
        sidebarLayout(
          sidebarPanel(
            width = 3,

            selectizeInput(ns("checkis_istd_dis"), "Discard internal standard", choices = istd.name, multiple = TRUE),
            withBusyIndicatorUI(actionButton(ns("checkis_istd_dis_btn"), "Discard", class = "btn-primary")),
            br(),

            selectInput(ns("checkis_impute_istd_type"), "Missing values imputation method", c(
              "LoD",
              "Half minimum" = "HF",
              "min",
              "median",
              "mean"
            )),
            withBusyIndicatorUI(actionButton(ns("checkis_impute_istd_btn"), "Impute", class = "btn-primary")),
            hr(),

            div(style = "display: flex; gap: 8px;",
              withBusyIndicatorUI(actionButton(ns("checkis_reset_btn"), "Reset", style = "display: inline-block;")),
              withBusyIndicatorUI(actionButton(ns("checkis_undo_btn"), "Undo", style = "display: inline-block;")),
              withBusyIndicatorUI(actionButton(ns("checkis_done_btn"), "Save", class = "btn-primary", style = "display: inline-block;"))
            ),
            hr(),
            h4("Preprocessing steps"),
            dataTableOutput(ns("history_table_checkis"))

          ),
          mainPanel(
            width = 7,
            fluidRow(
              column(6, plotlyOutput(ns("checkis_rsd_plot"), width = "900px", height = "600px"))
            ),
            
            br(),

            fluidRow(
              column(6, plotlyOutput(ns("checkis_istd_plot"), width = "1200px", height = "2000px"))
            )
          )
        )
      ),

      tabPanel(
        "Imputation",
        br(),
        sidebarLayout(
          sidebarPanel(
            width = 3,

            selectInput(ns("impute_filter_type"), "Remove sample / feature with too many missing values", c("Sample", "Feature")),
            numericInput(ns("impute_filter_by_missing_thres"), "Remove sample / feature with more than this percentage of missing values (%)", 30, min = 0, max = 100),
            withBusyIndicatorUI(actionButton(ns("impute_filter_by_missing_btn"), "Discard", class = "btn-primary")),
            hr(),

            selectInput(ns("impute_type"), "Missing values imputation method", c(
              "LoD",
              "Half minimum" = "HF",
              "min",
              "median",
              "mean"
            )),
            withBusyIndicatorUI(actionButton(ns("impute_btn"), "Impute", class = "btn-primary")),
            hr(),

            div(style = "display: flex; gap: 8px;",
              withBusyIndicatorUI(actionButton(ns("impute_reset_btn"), "Reset", style = "display: inline-block;")),
              withBusyIndicatorUI(actionButton(ns("impute_undo_btn"), "Undo", style = "display: inline-block;")),
              withBusyIndicatorUI(actionButton(ns("impute_done_btn"), "Save", class = "btn-primary", style = "display: inline-block;"))
            ),
            hr(),
            h4("Preprocessing steps"),
            dataTableOutput(ns("history_table_impute"))

          ),
          mainPanel(
            width = 7,
            fluidRow(
              column(6, tableOutput(ns("impute_summary_table"))),
              column(6, plotlyOutput(ns("impute_missing_top_plot"), height = "350px", width = "700px"))
            ),
            fluidRow(
              column(6, plotOutput(ns("impute_missing_left_plot"), height = "350px", width = "650px")),
              column(6, plotlyOutput(ns("impute_missing_bottom_plot"), height = "350px", width = "700px"))
            )
          )
        )
      ),

      tabPanel(
        "Filter",
        br(),
        sidebarLayout(
          sidebarPanel(
            width = 3,

            selectInput(ns("filter_type"), "Filter based on", c(
              "Samples",
              "Features",
              "Relative standard deviation (RSD)",
              "Sample type"
            )),

            conditionalPanel(
              condition = sprintf("input['%s'] == 'Samples'", ns("filter_type")),
              selectizeInput(ns("filter_sample_dis"), "Discard samples", choices = sample.name, multiple = TRUE),
              withBusyIndicatorUI(actionButton(ns("filter_sample_dis_btn"), "Discard", class = "btn-primary"))
            ),

            conditionalPanel(
              condition = sprintf("input['%s'] == 'Features'", ns("filter_type")),
              selectizeInput(ns("filter_feature_dis"), "Discard features", choices = feature.name, multiple = TRUE),
              withBusyIndicatorUI(actionButton(ns("filter_feature_dis_btn"), "Discard", class = "btn-primary"))
            ),

            conditionalPanel(
              condition = sprintf("input['%s'] == 'Relative standard deviation (RSD)'", ns("filter_type")),
              numericInput(ns("filter_rsd_thres"), "Remove features with more than this RSD in pool samples", 20, min = 0, max = 100),
              withBusyIndicatorUI(actionButton(ns("filter_rsd_btn"), "Discard", class = "btn-primary"))
            ),

            conditionalPanel(
              condition = sprintf("input['%s'] == 'Sample type'", ns("filter_type")),
              selectizeInput(ns("filter_sample_type_dis"), "Discard samples", choices = sample.type.name, multiple = TRUE),
              withBusyIndicatorUI(actionButton(ns("filter_sample_type_dis_btn"), "Discard", class = "btn-primary"))
            ),

            hr(),

            selectInput(ns("filter_color_sample_by"), "Color samples by", choices = covariates, selected = cov.default),

            conditionalPanel(
              condition = sprintf("input['%s'] == 'Highlight'", ns("filter_color_sample_by")),
              selectizeInput(ns("filter_highlight_sample"), "Highlight samples", choices = sample.name, multiple = TRUE)
            ),

            hr(),
            div(style = "display: flex; gap: 8px;",
              withBusyIndicatorUI(actionButton(ns("filter_reset_btn"), "Reset", style = "display: inline-block;")),
              withBusyIndicatorUI(actionButton(ns("filter_undo_btn"), "Undo", style = "display: inline-block;")),
              withBusyIndicatorUI(actionButton(ns("filter_done_btn"), "Save", class = "btn-primary", style = "display: inline-block;"))
            ),

            hr(),

            h4("Preprocessing steps"),
            dataTableOutput(ns("history_table_filter"))

          ),
          mainPanel(
            width = 7,
            fluidRow(
              column(6, tableOutput(ns("filter_summary_table"))),
              column(6, plotlyOutput(ns("filter_summary_top_plot"), height = "500px", width = "600px"))
            ),
            fluidRow(
              column(6, plotlyOutput(ns("filter_summary_bottom_plot"), height = "500px", width = "1200px"))
            )
          )
        )
      ),

      tabPanel(
        "Normalization",
        br(),
        sidebarLayout(
          sidebarPanel(
            width = 3,

            selectInput(ns("norm_type"), "Normalization method", c(
              "Best IS" = "bestis",
              "Lowest CV" = "low_cv",
              "PQN" = "pqn",
              "Nomis" = "nomis",
              "Cubic splines" = "qspline",
              "Loess" = "loess",
              "Sum" = "sum",
              "Median" = "median"
            )),

            withBusyIndicatorUI(actionButton(ns("norm_btn"), "Normalize", class = "btn-primary")),

            hr(),

            div(style = "display: flex; gap: 8px;",
              withBusyIndicatorUI(actionButton(ns("norm_reset_btn"), "Reset", style = "display: inline-block;")),
              withBusyIndicatorUI(actionButton(ns("norm_undo_btn"), "Undo", style = "display: inline-block;")),
              withBusyIndicatorUI(actionButton(ns("norm_done_btn"), "Save", class = "btn-primary", style = "display: inline-block;"))
            ),

            hr(),
            downloadButton(ns("download_data_norm"), "Download normalized data"),

            hr(),

            h4("Preprocessing steps"),
            dataTableOutput(ns("history_table_norm"))
          ),
          mainPanel(
            width = 7,
            fluidRow(
              column(6, tableOutput(ns("norm_summary_table"))),
              column(6, plotlyOutput(ns("norm_rsd_plot"), height = "350px", width = "350px"))
            ),
            fluidRow(
              column(6, plotlyOutput(ns("norm_summary_top_plot"), height = "450px", width = "500px")),
              column(6, plotlyOutput(ns("norm_summary_bottom_plot"), height = "450px", width = "500px"))
            )
          )
        )
      )

    )
  )
}
