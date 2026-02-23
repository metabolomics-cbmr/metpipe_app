import_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    ##### Functions

    update_inputs <- function(session) {
      updateCovariate(session)
      updateSample(session)
    }

    # Update samples
    updateSample <- function(session) {
      data.loaded <- vals$datalist$data
      sample.name <- rownames(data.loaded)
      feature.name <- colnames(data.loaded)

      data.istd <- vals$datalist$data.istd
      istd.name <- colnames(data.istd)

      # Check istd
      updateSelectInput(session, "checkis_istd_dis", choices = istd.name)

      # Filter
      updateSelectInput(session, "filter_sample_dis", choices = sample.name)
      updateSelectInput(session, "filter_feature_dis", choices = feature.name)
      updateSelectInput(session, "filter_highlight_sample", choices = sample.name)

      # LM
      updateSelectInput(session, "lm_plot_met", choices = feature.name)
      updateSelectInput(session, "lmm_plot_met", choices = feature.name)
      updateSelectInput(session, "ancova_plot_met", choices = feature.name)
    }

    # Update covariate
    updateCovariate <- function(session) {
      sample.info <- vals$datalist$sample.info
      covariates <- colnames(sample.info[, -c(1:3)])
      cov.default <- "Sample.type"
      sample.type.name <- unique(sample.info$Sample.type)

      # Filter
      updateSelectInput(session, "filter_color_sample_by", choices = covariates, selected = cov.default)
      updateSelectInput(session, "filter_sample_type_dis", choices = sample.type.name)
      updateSelectInput(session, "dr_oplsda_by", choices = covariates)
      updateSelectInput(session, "dr_color_sample_by", choices = covariates)

      # LM
      updateSelectInput(session, "lm_independent_vars", choices = covariates)
      updateSelectInput(session, "lm_coef_show", choices = NULL)
      updateSelectInput(session, "lmm_independent_vars", choices = covariates)
      updateSelectInput(session, "lmm_random_vars", choices = covariates)
      updateSelectInput(session, "lmm_coef_show", choices = NULL)
      updateSelectInput(session, "anova_factor_vars", choices = covariates)

      updateSelectInput(session, "ancova_factor_vars", choices = covariates)
      updateSelectInput(session, "ancova_covariates", choices = covariates)
      updateSelectInput(session, "ancova_coef_show", choices = NULL)
    }

    ##### Server

    output$download_preprocess_example <- downloadHandler(
      filename = function() {
        paste("preprocess_example", "xlsx", sep = ".")
      },
      content = function(file) {
        file.copy("example_data/Example_06_00_Import.xlsx", file)
      }
    )

    observeEvent(input$upload_example, {
      withBusyIndicatorServer(session$ns("upload_example"), {
        if (input$example_data == "toy") {
          data.peaks.loaded <-
            readxl::read_excel("example_data/Example_06_02_01_peaklist_IEM_no_standard_name.xlsx")

          peaks <-
            data.peaks.loaded %>%
              mutate(mz = NA_real_, rt = NA_real_) %>%
              select(mz, rt, Identity, everything())

          data.design <-
            readxl::read_excel("example_data/Example_06_02_02_sample_info_IEM_no_standard_name.xlsx")

          sample.info <-
            data.design %>%
              mutate(Sample.name = trimws(Sample.name)) 

          # Preserve raw uploaded sample metadata for export before adding derived columns
          vals$sample.info.uploaded <- sample.info

          sample.info[, "Highlight"] <- rep("Others", nrow(sample.info))

          datalist <-
            prepare_datalist(
              peaks = peaks,
              sample.info = sample.info,
              sample.pattern = NULL,
              type.to.remove = NULL
            )
         }

        # Update vals
        vals$datalist <- datalist
        vals$datalist.pre <- vals$datalist
        vals$datalist$pre.method <- data.frame(step = "", method = "")

        # Update ui
        update_inputs(session)
      })
    })

    observeEvent(input$upload_DataFiles, {
      withBusyIndicatorServer(session$ns("upload_DataFiles"), {
        tryCatch({
          notify_error <- function(msg) {
            showNotification(msg, type = "error", duration = NULL)
          }

          if (is.null(input$peaks) || is.null(input$peaks$datapath)) {
            notify_error("Please upload a peaks file before continuing.")
            return()
          }

          if (stringr::str_ends(input$peaks$datapath, "xlsx")) {
            data.peaks.loaded <- readxl::read_excel(input$peaks$datapath)
          } else {
            data.peaks.loaded <- read.table(
              file = input$peaks$datapath,
              header = TRUE,
              sep = input$sep.datafiles,
              stringsAsFactors = FALSE,
              check.names = FALSE
            )
          }

          required_cols <- c("Identity")
          missing_cols <- setdiff(required_cols, colnames(data.peaks.loaded))
          if (length(missing_cols) > 0) {
            notify_error(paste("Peaks file is missing required columns:", paste(missing_cols, collapse = ", ")))
            return()
          }
          if (ncol(data.peaks.loaded) < 2) {
            notify_error("Peaks file must have at least one sample intensity column.")
            return()
          }

          if (!is.null(input$design)) {
            if (stringr::str_ends(input$design$datapath, "xlsx")) {
              data.design <- readxl::read_excel(input$design$datapath) %>%
                mutate(Sample.name = trimws(Sample.name))
            } else {
              data.design <- read.table(
                file = input$design$datapath,
                header = TRUE,
                sep = input$sep.datafiles,
                stringsAsFactors = FALSE,
                check.names = FALSE
              ) %>%
                mutate(Sample.name = trimws(Sample.name))
            }

            if (!"Sample.name" %in% colnames(data.design)) {
              notify_error("Design file must contain a 'Sample.name' column.")
              return()
            }
          } else {
            data.design <- NULL
          }

          peaks <- 
            data.peaks.loaded %>%
              mutate(mz = NA_real_, rt = NA_real_) %>%
              select(mz, rt, Identity, dplyr::everything())
          
          sample.info <- data.design

          if (is.null(sample.info) || nrow(sample.info) == 0) {
            notify_error("No samples were detected. Check that sample columns are present and match the design file (if provided).")
            return()
          }

          # Preserve raw uploaded sample metadata for export before adding derived columns
          vals$sample.info.uploaded <- sample.info

          sample.info[, "Highlight"] <- rep("Others", nrow(sample.info))

          datalist <-
            prepare_datalist(
              peaks = peaks,
              sample.info = sample.info,
              sample.pattern = NULL,
              type.to.remove = NULL
            )

          # update vals
          vals$datalist <- datalist
          vals$datalist.pre <- vals$datalist

          # Update ui
          update_inputs(session)
        }, error = function(e) {
          showNotification(paste0("Upload failed: ", e$message), type = "error", duration = NULL)
        })
      })
    })

    output$upload_summary <- renderUI({
      dat <- vals$datalist
      if (is.null(dat) || is.null(dat$data)) return(NULL)
      sample_n <- nrow(dat$data)
      feature_n <- ncol(dat$data)
      sample_types <- if (!is.null(dat$sample.info) && "Sample.type" %in% colnames(dat$sample.info)) {
        paste(unique(dat$sample.info$Sample.type), collapse = ", ")
      } else {
        "N/A"
      }
      tagList(
        strong("Loaded dataset"), br(),
        span(paste0("Samples: ", sample_n, " | Features: ", feature_n, " | Sample types: ", sample_types))
      )
    })
  
  })
}