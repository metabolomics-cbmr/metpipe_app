preprocess_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # Nested import module for data loading
    import_server("import")

    # Helpers to refresh UI choices after data changes
    update_inputs <- function(session) {
      updateCovariate(session)
      updateSample(session)
    }

    updateSample <- function(session) {
      data.loaded <- vals$datalist$data
      if (is.null(data.loaded)) return()

      sample.name <- rownames(data.loaded)
      feature.name <- colnames(data.loaded)

      data.istd <- vals$datalist$data.istd
      istd.name <- if (is.null(data.istd)) character(0) else colnames(data.istd)

      updateSelectInput(session, "checkis_istd_dis", choices = istd.name)
      updateSelectInput(session, "filter_sample_dis", choices = sample.name)
      updateSelectInput(session, "filter_feature_dis", choices = feature.name)
      updateSelectInput(session, "filter_highlight_sample", choices = sample.name)
    }

    updateCovariate <- function(session) {
      sample.info <- vals$datalist$sample.info
      if (is.null(sample.info)) return()

      covariates <- if (ncol(sample.info) > 3) colnames(sample.info[, -c(1:3)]) else character(0)
      cov.default <- "Sample.type"
      sample.type.name <- unique(sample.info$Sample.type)

      updateSelectInput(session, "filter_color_sample_by", choices = covariates, selected = if (length(covariates)) cov.default else NULL)
      updateSelectInput(session, "filter_sample_type_dis", choices = sample.type.name)

      # keep server-side default for plotting when nothing selected yet
      if (is.null(vals$color_group) || is.na(vals$color_group)) {
        vals$color_group <- cov.default
      }
    }

    # Populate inputs as soon as datalist is available/changes
    observeEvent(vals$datalist, {
      update_inputs(session)
    }, ignoreNULL = TRUE)

    # Ensure Check IS select shows current internal standards
    observeEvent(vals$datalist$data.istd, {
      istd_cols <- vals$datalist$data.istd
      if (!is.null(istd_cols)) {
        updateSelectInput(session, "checkis_istd_dis", choices = colnames(istd_cols))
      }
    }, ignoreNULL = TRUE)

    # Simple per-tab history for undo (last 10 states)
    ensure_history <- function() {
      if (is.null(vals$preprocess_history)) vals$preprocess_history <- list()
    }

    push_history <- function() {
      ensure_history()
      vals$preprocess_history <- c(list(vals$datalist), vals$preprocess_history)
      if (length(vals$preprocess_history) > 10) {
        vals$preprocess_history <- vals$preprocess_history[1:10]
      }
    }

    undo_last <- function() {
      if (is.null(vals$preprocess_history) || length(vals$preprocess_history) == 0) {
        showNotification("Nothing to undo in this tab.", type = "warning")
        return()
      }
      prev <- vals$preprocess_history[[1]]
      vals$preprocess_history <- vals$preprocess_history[-1]
      vals$datalist <- prev
      vals$datalist.temp <- prev
      update_inputs(session)
      showNotification("Reverted last change in this tab.", type = "message")
    }

    ##### Check internal standard
    observeEvent(input$checkis_istd_dis_btn, {
      withBusyIndicatorServer(session$ns("checkis_istd_dis_btn"), {

        push_history()

        discard_istd <- input$checkis_istd_dis
        data.istd <- vals$datalist$data.istd

        istd.names <- colnames(data.istd)
        istd.keep <- !istd.names %in% discard_istd

        vals$datalist$data.istd <- data.istd[, istd.keep]

        vals$datalist$pre.method <-
          vals$datalist$pre.method %>%
          tibble::add_row(step = "filter istd", method = discard_istd)

        vals$datalist.temp <- vals$datalist

        update_inputs(session)
      })
    })

    observeEvent(input$checkis_impute_istd_btn, {
      withBusyIndicatorServer(session$ns("checkis_impute_istd_btn"), {

        push_history()

        data.istd <- vals$datalist$data.istd
        method <- input$checkis_impute_istd_type

        data.imputed <-
          impute_various_methods(
            x = data.istd,
            method = method
          )

        vals$datalist$data.istd <- data.imputed$x

        vals$datalist$pre.method <-
          vals$datalist$pre.method %>%
          add_row(step = "istd imputation", method = data.imputed$method)

        vals$datalist.temp <- vals$datalist

        update_inputs(session)
      })
    })

    observeEvent(input$checkis_reset_btn, {
      withBusyIndicatorServer(session$ns("checkis_reset_btn"), {
        vals$datalist <- vals$datalist.pre
        vals$datalist.temp <- vals$datalist.pre
        update_inputs(session)
      })
    })

    observeEvent(input$checkis_undo_btn, {
      withBusyIndicatorServer(session$ns("checkis_undo_btn"), {
        undo_last()
      })
    })

    observeEvent(input$checkis_done_btn, {
      withBusyIndicatorServer(session$ns("checkis_done_btn"), {
        if (!is.null(vals$datalist.temp)) {
          vals$datalist.pre <- vals$datalist.temp
        }
        update_inputs(session)
      })
    })

    output$checkis_rsd_plot <- renderPlotly({
      data.loaded <- vals$datalist$data %>% as.data.frame()
      data.istd <- vals$datalist$data.istd %>% as.data.frame()
      sample.info <- vals$datalist$sample.info

      sampled_data <-
        cbind(colnames(data.istd), t(data.istd)) %>%
        as.data.frame() %>%
        pivot_longer(-1, names_to = "Sample.name", values_to = "Intensity") %>%
        left_join(sample.info, by = "Sample.name") %>%
        rename(ISTD = V1) %>%
        mutate(Intensity = as.numeric(Intensity))

      summary <-
        sampled_data %>%
        group_by(ISTD, Sample.type) %>%
        summarize(RSD = sd(Intensity, na.rm = TRUE) / mean(Intensity, na.rm = TRUE) * 100)

      p <-
        ggplot(summary, aes(x = ISTD, y = RSD, fill = Sample.type)) +
        geom_bar(stat = "Identity", position = "dodge") +
        scale_x_discrete(limits = rev) +
        theme_bw() +
        labs(
          x = "Internal standards",
          y = "RSD (%)"
        ) +
        coord_flip()

      return(p)
    })

    output$checkis_istd_plot <- renderPlotly({
      data.loaded <- vals$datalist$data %>% as.data.frame()
      data.istd <- vals$datalist$data.istd %>% as.data.frame()
      sample.info <- vals$datalist$sample.info

      if (!"Run.order" %in% colnames(sample.info)) {
        sample.info$Run.order <- 1:nrow(sample.info)
      }

      data.istd.plot <-
        cbind(colnames(data.istd), t(data.istd)) %>%
        as.data.frame() %>%
        pivot_longer(-1, names_to = "Sample.name", values_to = "Intensity") %>%
        left_join(sample.info, by = "Sample.name") %>%
        rename(Istd = V1) %>%
        mutate(Intensity = as.numeric(Intensity))

      p <-
        ggplot(
          data.istd.plot,
          aes(x = Run.order, y = Intensity, text = Sample.name)
        ) +
        geom_col() +
        facet_grid(Istd ~ ., scales = "free_y", space = "free") +
        theme(
          axis.title.x = element_blank(),
          axis.text.x = element_blank(),
          axis.ticks.x = element_blank(),
          strip.text.y = element_text(size = 11, face = "bold")
        )

      return(p)
    })

    output$download_data_checkis <- downloadHandler(
      filename = function() {
        paste("Preprocessed_data_", Sys.Date(), ".xlsx", sep = "")
      },
      content = function(file) {
        output <- cbind(Sample.name = rownames(vals$datalist$data), vals$datalist$data)
        method <- vals$datalist$pre.method[-1, ]

        wb <- createWorkbook()
        addWorksheet(wb, "Preprocessed.data")
        writeData(wb, "Preprocessed.data", output)
        addWorksheet(wb, "Preprocessing.method")
        writeData(wb, "Preprocessing.method", method)

        saveWorkbook(wb, file = file)
      }
    )

    ##### Imputation
    observeEvent(input$impute_filter_by_missing_btn, {
      withBusyIndicatorServer(session$ns("impute_filter_by_missing_btn"), {

        push_history()

        type <- tolower(input$impute_filter_type)
        threshold <- input$impute_filter_by_missing_thres

        data.loaded <- vals$datalist$data

        data.filtered <-
          filter_by_missing(
            data.loaded,
            method = type,
            threshold = threshold
          )

        if (type == "sample") {
          vals$datalist <- lapply(
            vals$datalist,
            function(x) {
              if (nrow(x) == length(data.filtered$index)) {
                x <- x[data.filtered$index, ]
              }
              return(x)
            }
          )
        } else if (type == "feature") {
          vals$datalist$data <- data.filtered$x
        }

        vals$datalist$pre.method <-
          vals$datalist$pre.method %>%
          add_row(step = "filter by missing", method = data.filtered$method)

        vals$datalist.temp <- vals$datalist

        update_inputs(session)
      })
    })

    observeEvent(input$impute_btn, {
      withBusyIndicatorServer(session$ns("impute_btn"), {

        push_history()

        data.loaded <- vals$datalist$data
        method <- input$impute_type

        data.imputed <-
          impute_various_methods(
            x = data.loaded,
            method = method
          )

        vals$datalist$data <- data.imputed$x

        vals$datalist$pre.method <-
          vals$datalist$pre.method %>%
          add_row(step = "missing imputation", method = data.imputed$method)

        vals$datalist.temp <- vals$datalist

        update_inputs(session)
      })
    })

    observeEvent(input$impute_reset_btn, {
      withBusyIndicatorServer(session$ns("impute_reset_btn"), {
        vals$datalist <- vals$datalist.pre
        vals$datalist.temp <- vals$datalist.pre
        update_inputs(session)
      })
    })

    observeEvent(input$impute_undo_btn, {
      withBusyIndicatorServer(session$ns("impute_undo_btn"), {
        undo_last()
      })
    })

    observeEvent(input$impute_done_btn, {
      withBusyIndicatorServer(session$ns("impute_done_btn"), {
        if (!is.null(vals$datalist.temp)) {
          vals$datalist.pre <- vals$datalist.temp
        }
        update_inputs(session)
      })
    })

    output$impute_missing_left_plot <- renderPlot({
      data.loaded <- data.frame(vals$datalist$data)

      df <- data.loaded %>%
        rownames_to_column("Sample") %>%
        pivot_longer(-Sample, names_to = "Feature", values_to = "var") %>%
        mutate(isna = is.na(var) | var == 0) %>%
        arrange(Sample, Feature)

      p <- ggplot(df, aes(x = Feature, y = Sample, fill = isna)) +
        geom_tile(alpha = 0.8) +
        scale_fill_manual(
          name = "",
          values = c("#90CDD0", "#EDDF9C"),
          labels = c("Present", "Missing")
        ) +
        labs(title = "Missing values") +
        theme(
          axis.text.x = element_blank(),
          axis.text.y = element_blank()
        )

      return(p)
    })

    output$impute_missing_top_plot <- renderPlotly({
      data.loaded <- vals$datalist$data
      miss.sample <- data.frame(
        Sample = rownames(data.loaded),
        missing = apply(data.loaded, 1, function(x) {
          sum(is.na(x) | x == 0) / length(x) * 100
        })
      )

      if (nrow(miss.sample) > 0) {
        p <- ggplot(miss.sample, aes(x = Sample, y = missing)) +
          geom_bar(stat = "identity") +
          labs(
            x = "Samples",
            y = "Proportion of missing values (%)"
          ) +
          theme(axis.text.x = element_blank())
        return(p)
      }
    })

    output$impute_missing_bottom_plot <- renderPlotly({
      data.loaded <- vals$datalist$data
      miss.feature <- data.frame(
        Feature = colnames(data.loaded),
        missing = apply(data.loaded, 2, function(x) {
          sum(is.na(x) | x == 0) / length(x) * 100
        })
      )

      p <- ggplot(miss.feature, aes(x = Feature, y = missing)) +
        geom_bar(stat = "identity") +
        labs(
          x = "Features",
          y = "Proportion of missing values (%)"
        ) +
        theme(axis.text.x = element_blank())
      return(p)
    })

    output$impute_summary_table <- renderTable({
      data.loaded <- vals$datalist$data

      dat <- list()
      dat["Number of samples"] <- nrow(data.loaded)
      dat["Number of features"] <- ncol(data.loaded)
      dat["Number of samples with missing values"] <-
        sum(apply(data.loaded, 1, function(x) {
          sum(is.na(x) | x == 0) > 0
        }))
      dat["Number of features with missing values"] <-
        sum(apply(data.loaded, 2, function(x) {
          sum(is.na(x) | x == 0) > 0
        }))

      df <- as.data.frame(unlist(dat))

      df$temp <- rownames(df)
      colnames(df) <- c("", "Summary")
      df <- df[, c(2, 1)]
      df[, 2] <- as.character(round(df[, 2]))
      return(df)
    })

    output$download_data_imputed <- downloadHandler(
      filename = function() {
        paste("Preprocessed_data_", Sys.Date(), ".xlsx", sep = "")
      },
      content = function(file) {
        output <- cbind(Sample.name = rownames(vals$datalist$data), vals$datalist$data)
        method <- vals$datalist$pre.method[-1, ]

        wb <- createWorkbook()
        addWorksheet(wb, "Preprocessed.data")
        writeData(wb, "Preprocessed.data", output)
        addWorksheet(wb, "Preprocessing.method")
        writeData(wb, "Preprocessing.method", method)

        saveWorkbook(wb, file = file)
      }
    )

    ##### Filter
    observeEvent(input$filter_sample_dis_btn, {
      withBusyIndicatorServer(session$ns("filter_sample_dis_btn"), {

        discard_samples <- input$filter_sample_dis
        data.loaded <- vals$datalist$data

        sample.names <- rownames(data.loaded)
        sample.keep <- !sample.names %in% discard_samples

        datalist_filtered <- lapply(
          vals$datalist,
          function(x) {
            if (nrow(x) == length(sample.keep)) {
              x <- x[sample.keep, ]
            }
            return(x)
          }
        )

        vals$datalist <- datalist_filtered
        vals$datalist$pre.method <-
          vals$datalist$pre.method %>%
          add_row(step = "filter sample", method = discard_samples)

        vals$datalist.temp <- vals$datalist

        update_inputs(session)
      })
    })

    observeEvent(input$filter_feature_dis_btn, {
      withBusyIndicatorServer(session$ns("filter_feature_dis_btn"), {

        discard_features <- input$filter_feature_dis
        data.loaded <- vals$datalist$data

        feature.names <- colnames(data.loaded)
        feature.keep <- !feature.names %in% discard_features

        vals$datalist$data <- data.loaded[, feature.keep]
        vals$datalist$pre.method <-
          vals$datalist$pre.method %>%
          add_row(step = "filter feature", method = discard_features)

        vals$datalist.temp <- vals$datalist

        update_inputs(session)
      })
    })

    observeEvent(input$filter_rsd_btn, {
      withBusyIndicatorServer(session$ns("filter_rsd_btn"), {

        data.loaded <- vals$datalist$data
        sample.info <- vals$datalist$sample.info

        rsd <- apply(data.loaded[sample.info$Sample.type == "PO", ], 2, function(x) {
          sd(x, na.rm = TRUE) / mean(x, na.rm = TRUE)
        })
        feature.keep <- rsd < input$filter_rsd_thres / 100

        datalist_filtered <- vals$datalist
        datalist_filtered$loaded <- data.loaded[, feature.keep]

        vals$datalist <- datalist_filtered
        vals$datalist$pre.method <-
          vals$datalist$pre.method %>%
          add_row(step = "filter by RSD", method = paste0("RSD > ", input$filter_rsd_thres))

        vals$datalist.temp <- vals$datalist

        update_inputs(session)
      })
    })

    observeEvent(input$filter_sample_type_dis_btn, {
      withBusyIndicatorServer(session$ns("filter_sample_type_dis_btn"), {

        discard_sample_type <- input$filter_sample_type_dis
        data.loaded <- vals$datalist$data
        sample.type <- vals$datalist$sample.info$"Sample.type"

        sample.names <- rownames(data.loaded)
        sample.keep <- !sample.type %in% discard_sample_type

        datalist_filtered <- lapply(
          vals$datalist,
          function(x) {
            if (nrow(x) == length(sample.keep)) {
              x <- x[sample.keep, ]
            }
            return(x)
          }
        )

        vals$datalist <- datalist_filtered
        vals$datalist$pre.method <-
          vals$datalist$pre.method %>%
          add_row(step = "filter by sample type", method = discard_sample_type)

        vals$datalist.temp <- vals$datalist

        update_inputs(session)
      })
    })

    observeEvent(input$filter_reset_btn, {
      withBusyIndicatorServer(session$ns("filter_reset_btn"), {
        vals$datalist <- vals$datalist.pre
        vals$datalist.temp <- vals$datalist.pre
        update_inputs(session)
      })
    })

    observeEvent(input$filter_undo_btn, {
      withBusyIndicatorServer(session$ns("filter_undo_btn"), {
        undo_last()
      })
    })

    observeEvent(input$filter_done_btn, {
      withBusyIndicatorServer(session$ns("filter_done_btn"), {
        if (!is.null(vals$datalist.temp)) {
          vals$datalist.pre <- vals$datalist.temp
        }
        update_inputs(session)
      })
    })

    observeEvent(input$filter_color_sample_by, {
      withBusyIndicatorServer(session$ns("filter_color_sample_by"), {
        vals$color_group <- input$filter_color_sample_by
      })
    })

    observeEvent(input$filter_highlight_sample, {
      withBusyIndicatorServer(session$ns("filter_highlight_sample"), {
        push_history()
        hilight.sample <- input$filter_highlight_sample
        data.loaded <- vals$datalist$data

        new.group <- rownames(data.loaded)
        new.group[new.group %in% hilight.sample] <- "Highlighted"
        new.group[!new.group == "Highlighted"] <- "Others"

        vals$datalist$sample.info[, "Highlight"] <- new.group
        vals$color_group <- "Highlight"
      })
    })

    output$filter_summary_top_plot <- renderPlotly({
      covariate <- vals$color_group

      sample.info <-
        vals$datalist$sample.info %>%
        as.data.frame()

      if (is.null(covariate) || !covariate %in% colnames(sample.info)) return(NULL)

      sample.info[, covariate] <- factor(sample.info[, covariate])

      p <- plot_PCA(
        x = vals$datalist$data,
        group = sample.info[, covariate],
        xlim = NULL,
        ylim = NULL,
        print = FALSE
      )
      return(p)
    })

    output$filter_summary_bottom_plot <- renderPlotly({
      data.imputed <- impute_various_methods(
        x = vals$datalist$data,
        method = "LoD"
      )$x

      result.pca <- mdatools::pca(data.imputed, 10, scale = TRUE)

      Q <- data.frame(
        Sample = rownames(data.imputed),
        result.pca$res$cal$Q
      ) %>%
        gather(-Sample, key = "Component", value = "Q")

      T2 <- data.frame(
        Sample = rownames(data.imputed),
        result.pca$res$cal$T2
      ) %>%
        gather(-Sample, key = "Component", value = "T2")

      data.plot <- cbind(Q, T2 = T2[, 3])

      sample.info <- vals$datalist$sample.info %>% as.data.frame()
  color_var <- vals$color_group
  if (is.null(color_var) || !color_var %in% colnames(sample.info)) return(NULL)

  covariate <- as.factor(sample.info[, color_var])

      p1 <- ggplot(data.plot[data.plot$Component == "Comp.1", ], aes(x = T2, y = Q, text = Sample)) +
        geom_point(aes(color = covariate), alpha = 0.5) +
        theme(legend.title = element_blank()) +
        labs(x = "T2", y = "Q")
      p1 <- style(p1, showlegend = FALSE)

      p2 <- ggplot(data.plot[data.plot$Component == "Comp.2", ], aes(x = T2, y = Q, text = Sample)) +
        geom_point(aes(color = covariate), alpha = 0.5) +
        theme(legend.title = element_blank()) +
        labs(x = "T2", y = "")
      p2 <- style(p2, showlegend = FALSE)

      p3 <- ggplot(data.plot[data.plot$Component == "Comp.3", ], aes(x = T2, y = Q, text = Sample)) +
        geom_point(aes(color = covariate), alpha = 0.5) +
        theme(legend.title = element_blank()) +
        labs(x = "T2", y = "", title = "PC1 - PC3")

      p <- subplot(p1, p2, p3, margin = 0.01, shareX = TRUE, shareY = TRUE)
      return(p)
    })

    output$filter_summary_table <- renderTable({
      data.loaded <- vals$datalist$data

      dat <- list()
      dat["Number of Samples"] <- nrow(data.loaded)
      dat["Number of Features"] <- ncol(data.loaded)

      df <- as.data.frame(unlist(dat))

      df$temp <- rownames(df)
      colnames(df) <- c("", "Summary")
      df <- df[, c(2, 1)]
      df[, 2] <- as.character(round(df[, 2]))
      return(df)
    })

    output$download_data_filtered <- downloadHandler(
      filename = function() {
        paste("Preprocessed_data_", Sys.Date(), ".xlsx", sep = "")
      },
      content = function(file) {
        output <- cbind(Sample.name = rownames(vals$datalist$data), vals$datalist$data)
        method <- vals$datalist$pre.method[-1, ]

        wb <- createWorkbook()
        addWorksheet(wb, "Preprocessed.data")
        writeData(wb, "Preprocessed.data", output)
        addWorksheet(wb, "Preprocessing.method")
        writeData(wb, "Preprocessing.method", method)

        saveWorkbook(wb, file = file)
      }
    )

    ##### Normalization
    observeEvent(input$norm_btn, {
      withBusyIndicatorServer(session$ns("norm_btn"), {

        push_history()

        data.loaded <- vals$datalist$data
        data.istd <- vals$datalist$data.istd
        type <- vals$datalist$sample.info$"Sample.type"
        method <- input$norm_type

        if (method == "bestis") {
          result.normalization <-
            normalize_with_best_internal_standard(
              x = data.loaded,
              istds = data.istd,
              batch.wise = FALSE,
              type = type,
              use.type = "PO"
            )

          normalizer <-
            data.frame(
              Metabolite = colnames(result.normalization$x),
              Normalizer = result.normalization$best.istd
            )

          data.rsd.orig <-
            calculate_rsd(
              data = data.loaded,
              type = vals$datalist$sample.info$Sample.type,
              names.suffix = "rsd.orig"
            )$type.rsd

          data.rsd <-
            calculate_rsd(
              data = result.normalization$x,
              type = vals$datalist$sample.info$Sample.type,
              names.suffix = "rsd"
            )$type.rsd

          normalizer.output <-
            normalizer %>%
            left_join(data.rsd.orig, by = c("Metabolite" = "Identity")) %>%
            left_join(data.rsd, by = c("Metabolite" = "Identity")) %>%
            dplyr::rename(Identity = Metabolite)

          result.normalization$normalizer <- normalizer.output
        } else {
          result.normalization <-
            normalize_various_methods(
              x = data.loaded,
              istds = data.istd,
              batch.wise = FALSE,
              method = method,
              type = type,
              use.type = "PO"
            )
        }

        vals$datalist$data <- result.normalization$x
        vals$datalist$pre.method <-
          rbind(vals$datalist$pre.method, c(step = "normalization", method = method))
        vals$normalizer <- result.normalization$normalizer

        vals$datalist.temp <- vals$datalist

        update_inputs(session)
      })
    })

    observeEvent(input$norm_reset_btn, {
      withBusyIndicatorServer(session$ns("norm_reset_btn"), {
        vals$datalist <- vals$datalist.pre
        vals$datalist.temp <- vals$datalist.pre
        update_inputs(session)
      })
    })

    observeEvent(input$norm_undo_btn, {
      withBusyIndicatorServer(session$ns("norm_undo_btn"), {
        undo_last()
      })
    })

    observeEvent(input$norm_done_btn, {
      withBusyIndicatorServer(session$ns("norm_done_btn"), {
        if (!is.null(vals$datalist.temp)) {
          vals$datalist.pre <- vals$datalist.temp
        }
        update_inputs(session)
      })
    })

    output$norm_rsd_plot <- renderPlotly({
      vals$datalist$sample.info$"Sample.type" <- factor(vals$datalist$sample.info$"Sample.type")

      p <- plot_QC_RSD_boxplot_single(
        x = vals$datalist$data,
        type = vals$datalist$sample.info$"Sample.type",
        pool = "PO",
        print = FALSE
      ) +
        ggtitle("RSD in pool samples")

      return(p)
    })

    output$norm_summary_top_plot <- renderPlotly({
      vals$datalist$sample.info$"Sample.type" <- factor(vals$datalist$sample.info$"Sample.type")

      p <- plot_PCA(
        x = vals$datalist$data,
        group = vals$datalist$sample.info$"Sample.type",
        xlim = NULL,
        ylim = NULL,
        print = FALSE
      )
      return(p)
    })

    output$norm_summary_bottom_plot <- renderPlotly({
      vals$datalist$sample.info$"Batch" <- factor(vals$datalist$sample.info$"Batch")

      p <- plot_PCA(
        x = vals$datalist$data,
        group = vals$datalist$sample.info$"Batch",
        xlim = NULL,
        ylim = NULL,
        print = FALSE
      )
      return(p)
    })

    output$norm_summary_table <- renderTable({
      data.loaded <- vals$datalist$data

      dat <- list()
      dat["Number of Samples"] <- nrow(data.loaded)
      dat["Number of Features"] <- ncol(data.loaded)

      df <- as.data.frame(unlist(dat))

      df$temp <- rownames(df)
      colnames(df) <- c("", "Summary")
      df <- df[, c(2, 1)]
      df[, 2] <- as.character(round(df[, 2]))
      return(df)
    })

    output$download_data_norm <- downloadHandler(
      filename = function() {
        paste("Preprocessed_data_", Sys.Date(), ".xlsx", sep = "")
      },
      content = function(file) {
        data.current <- vals$datalist$data
        method <- vals$datalist$pre.method
        sample.meta <- if (!is.null(vals$sample.info.uploaded)) vals$sample.info.uploaded else vals$datalist$sample.info

        if (is.null(method) || nrow(method) == 0) {
          method <- data.frame(step = character(), method = character(), stringsAsFactors = FALSE)
        } else {
          method <- method %>% dplyr::filter(step != "")
        }

        # Add an explicit step counter so the history is clear in the export
        if (nrow(method) > 0) {
          method <- method %>% dplyr::mutate(`Step #` = dplyr::row_number()) %>%
            dplyr::select(`Step #`, step, method)
        }

        # Merge sample metadata with processed data when possible
        if (!is.null(sample.meta) && "Sample.name" %in% colnames(sample.meta)) {
          # Align data rows to sample meta order; drop samples not in meta
          data.aligned <- data.current[intersect(sample.meta$Sample.name, rownames(data.current)), , drop = FALSE]
          sample.meta.aligned <- sample.meta[sample.meta$Sample.name %in% rownames(data.current), , drop = FALSE]
          output <- cbind(sample.meta.aligned, data.aligned[match(sample.meta.aligned$Sample.name, rownames(data.aligned)), , drop = FALSE])
        } else {
          output <- cbind(Sample.name = rownames(data.current), data.current)
        }

        wb <- createWorkbook()
        addWorksheet(wb, "Preprocessed.data")
        writeData(wb, "Preprocessed.data", output)

        addWorksheet(wb, "Normalizer")
        if (is.null(vals$normalizer)) {
          writeData(wb, "Normalizer", data.frame(Note = "Normalization not run in this session", stringsAsFactors = FALSE))
        } else {
          writeData(wb, "Normalizer", vals$normalizer)
        }

        addWorksheet(wb, "Preprocessing.method")
        writeData(wb, "Preprocessing.method", method)

        saveWorkbook(wb, file = file)
      }
    )

    ##### History / status (shared renderer for multiple sidebars)
    render_history <- function(id) {
      output[[id]] <- renderDataTable({
        hist <- vals$datalist$pre.method
        if (is.null(hist) || nrow(hist) == 0) return(NULL)
        hist <- hist %>% dplyr::filter(step != "")
        if (nrow(hist) == 0) return(NULL)
        hist <- hist %>% dplyr::mutate(`Step #` = dplyr::row_number()) %>%
          dplyr::select(`Step #`, Step = step, Method = method)
        datatable(hist, options = list(pageLength = 10, searching = FALSE))
      })
    }

    lapply(
      c("history_table_checkis", "history_table_impute", "history_table_filter", "history_table_norm"),
      render_history
    )
  })
}