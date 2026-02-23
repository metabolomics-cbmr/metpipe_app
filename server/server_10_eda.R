eda_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # Store processed data for use in other tabs (now inside module)
    dist_processed_data <- reactiveVal(NULL)

    observeEvent(input$dist_apply, {
      withBusyIndicatorServer(session$ns("dist_apply"), {
        dat <- vals$datalist$data
        trans <- input$dist_transform
        scale_opt <- input$dist_scale
        if (is.null(dat)) return()

        dat_proc <- as.matrix(dat)
        # Transformation
        if (trans == "log10") {
          idx_pos <- which(dat_proc > 0, arr.ind = TRUE)
          dat_proc[idx_pos] <- log10(dat_proc[idx_pos])
          idx_nonpos <- which(dat_proc <= 0 | is.na(dat_proc), arr.ind = TRUE)
          if (length(idx_nonpos) > 0) dat_proc[idx_nonpos] <- NA_real_
        } else if (trans == "log2") {
          idx_pos <- which(dat_proc > 0, arr.ind = TRUE)
          dat_proc[idx_pos] <- log2(dat_proc[idx_pos])
          idx_nonpos <- which(dat_proc <= 0 | is.na(dat_proc), arr.ind = TRUE)
          if (length(idx_nonpos) > 0) dat_proc[idx_nonpos] <- NA_real_
        } else if (trans == "sqrt") {
          idx_nonneg <- which(dat_proc >= 0, arr.ind = TRUE)
          dat_proc[idx_nonneg] <- sqrt(dat_proc[idx_nonneg])
          idx_neg <- which(dat_proc < 0 | is.na(dat_proc), arr.ind = TRUE)
          if (length(idx_neg) > 0) dat_proc[idx_neg] <- NA_real_
        }
        # Scaling
        if (!is.null(scale_opt) && scale_opt %in% c("autoscale", "pareto")) {
          for (j in seq_len(ncol(dat_proc))) {
            mu <- mean(dat_proc[, j], na.rm = TRUE)
            sdv <- stats::sd(dat_proc[, j], na.rm = TRUE)
            if (!is.na(sdv) && sdv != 0) {
              if (scale_opt == "autoscale") {
                dat_proc[, j] <- (dat_proc[, j] - mu) / sdv
              } else if (scale_opt == "pareto") {
                dat_proc[, j] <- (dat_proc[, j] - mu) / sqrt(sdv)
              }
            } else {
              dat_proc[, j] <- rep(NA_real_, nrow(dat_proc))
            }
          }
        }
        rownames(dat_proc) <- rownames(dat)
        colnames(dat_proc) <- colnames(dat)
        dist_processed_data(dat_proc)
        shinyjs::show(selector = sprintf("[data-for-btn=%s] .btn-done-indicator", session$ns("dist_apply")))
        shinyjs::delay(2000, shinyjs::hide(selector = sprintf("[data-for-btn=%s] .btn-done-indicator", session$ns("dist_apply")), anim = TRUE, animType = "fade", time = 10))
        showNotification("Processed data applied. Other tabs now use the transformed/scaled data.", type = "message")
      })
    })

    # Reuse import module (same example data and loaders as preprocess)
    import_server("import")

    data_reactive <- reactive({
      dat <- dist_processed_data()
      if (!is.null(dat)) return(dat)
      vals$datalist$data
    })

    sample_info_reactive <- reactive({
      vals$datalist$sample.info
    })

    # Update selectors when data or sample info changes
    observe({
      dat <- data_reactive()
      sinfo <- sample_info_reactive()

      feature_choices <- if (!is.null(dat)) colnames(dat) else character(0)
      covariate_choices <- if (!is.null(sinfo)) colnames(sinfo) else character(0)

      updateSelectInput(session, "feature", choices = feature_choices, selected = feature_choices[1])
      updateSelectInput(session, "feature_color_by", choices = covariate_choices, selected = if (length(covariate_choices)) covariate_choices[1] else NULL)
      updateSelectInput(session, "pca_color_by", choices = covariate_choices, selected = if (length(covariate_choices)) covariate_choices[1] else NULL)
      updateSelectInput(session, "summary_strata", choices = c("None" = "", covariate_choices), selected = "")
      updateSelectInput(session, "missing_covariate1", choices = covariate_choices, selected = if (length(covariate_choices)) covariate_choices[1] else NULL)
      updateSelectInput(session, "missing_covariate2", choices = c("None" = "", covariate_choices), selected = "")
      updateSelectInput(session, "dist_feature", choices = c("All features" = "__all__", feature_choices), selected = if (length(feature_choices)) feature_choices[1] else "__all__")
      updateSelectInput(session, "dist_covariate", choices = c("None" = "", covariate_choices), selected = "")
      updateSelectInput(session, "miss_cov1", choices = covariate_choices, selected = if (length(covariate_choices)) covariate_choices[1] else NULL)
      updateSelectInput(session, "miss_cov2", choices = c("None" = "", covariate_choices), selected = "")
      updateSelectInput(session, "miss_feature", choices = c("All features" = "__all__", feature_choices), selected = if (length(feature_choices)) feature_choices[1] else "__all__")
      updateSelectInput(session, "outlier_pca_color", choices = c("None" = "", covariate_choices), selected = "")
      updateSelectInput(session, "outlier_box_feature", choices = feature_choices, selected = if (length(feature_choices)) feature_choices[1] else NULL)
      updateSelectInput(session, "outlier_box_group", choices = c("None" = "", covariate_choices), selected = "")
      updateSelectInput(session, "heatmap_strata", choices = c("None" = "", covariate_choices), selected = "")
    })

    output$summary_table <- renderDataTable({
      dat <- data_reactive()
      sinfo <- sample_info_reactive()
      strata_input <- input$summary_strata

      if (is.null(dat) || is.null(sinfo)) return(NULL)

      # Align sample info to the loaded data rows
      sinfo <- sinfo[match(rownames(dat), sinfo$Sample.name), , drop = FALSE]

      # Variables to summarise
      summary_vars <- setdiff(colnames(sinfo), c("Sample.name", "Highlight"))
      if (length(summary_vars) == 0) return(NULL)

      has_strata <- !is.null(strata_input) && nzchar(strata_input) && strata_input %in% summary_vars
      strata_levels <- if (has_strata) unique(sinfo[[strata_input]]) else "Overall"

      summarize_var <- function(var) {
        is_num <- is.numeric(sinfo[[var]])
        res_list <- lapply(strata_levels, function(s) {
          idx <- if (has_strata) sinfo[[strata_input]] == s else rep(TRUE, nrow(sinfo))
          vec <- sinfo[[var]][idx]
          if (is_num) {
            n <- sum(!is.na(vec))
            mean_val <- mean(vec, na.rm = TRUE)
            sd_val <- sd(vec, na.rm = TRUE)
            med_val <- stats::median(vec, na.rm = TRUE)
            q <- stats::quantile(vec, probs = c(0.25, 0.75), na.rm = TRUE, names = FALSE)
            data.frame(
              Strata = if (has_strata) s else "Overall",
              Variable = var,
              Level = "",
              N = n,
              Mean = round(mean_val, 3),
              SD = round(sd_val, 3),
              Median = round(med_val, 3),
              IQR = paste(round(q[1], 3), round(q[2], 3), sep = " - "),
              Count = NA,
              Percent = NA,
              stringsAsFactors = FALSE
            )
          } else {
            tab <- sort(table(vec, useNA = "ifany"), decreasing = TRUE)
            total <- sum(tab)
            data.frame(
              Strata = if (has_strata) s else "Overall",
              Variable = var,
              Level = names(tab),
              N = total,
              Mean = NA,
              SD = NA,
              Median = NA,
              IQR = NA,
              Count = as.integer(tab),
              Percent = round(100 * as.numeric(tab) / total, 1),
              stringsAsFactors = FALSE
            )
          }
        })
        do.call(rbind, res_list)
      }

      out <- do.call(rbind, lapply(summary_vars, summarize_var))

      DT::datatable(
        out,
        options = list(pageLength = 15, scrollX = TRUE, autoWidth = TRUE),
        rownames = FALSE,
        filter = "top"
      )
    })

    output$missing_plot <- renderPlot({
      dat <- data_reactive()
      sinfo <- sample_info_reactive()
      cov1 <- input$missing_covariate1
      cov2 <- input$missing_covariate2

      if (is.null(dat)) return(NULL)

      miss_sample <- data.frame(
        Sample.name = rownames(dat),
        missing_pct = apply(dat, 1, function(x) {
          sum(is.na(x) | x == 0) / length(x) * 100
        })
      )

      if (is.null(sinfo) || is.null(cov1) || !cov1 %in% colnames(sinfo)) {
        return(
          ggplot(miss_sample, aes(x = Sample.name, y = missing_pct)) +
            geom_bar(stat = "identity", fill = "#3c8dbc") +
            labs(x = "Samples", y = "Missing values (%)") +
            theme(axis.text.x = element_blank())
        )
      }

      sinfo <- sinfo[match(rownames(dat), sinfo$Sample.name), , drop = FALSE]
      df <- miss_sample %>% left_join(sinfo, by = "Sample.name")

      if (!is.null(cov2) && cov2 != "" && cov2 %in% colnames(df)) {
        summary <- df %>%
          group_by(.data[[cov1]], .data[[cov2]]) %>%
          summarise(
            `Mean missing (%)` = mean(missing_pct, na.rm = TRUE),
            Samples = n(),
            .groups = "drop"
          )

        ggplot(summary, aes_string(x = cov1, y = cov2, fill = "`Mean missing (%)`")) +
          geom_tile(color = "white") +
          geom_text(aes(label = sprintf("%.1f%%", `Mean missing (%)`)), size = 3) +
          scale_fill_gradient(low = "#d4f0f0", high = "#2c7fb8") +
          labs(x = cov1, y = cov2, fill = "Mean missing (%)")
      } else {
        summary <- df %>%
          group_by(.data[[cov1]]) %>%
          summarise(
            `Mean missing (%)` = mean(missing_pct, na.rm = TRUE),
            Samples = n(),
            .groups = "drop"
          )

        ggplot(summary, aes_string(x = cov1, y = "`Mean missing (%)`", fill = cov1)) +
          geom_col(alpha = 0.8) +
          labs(x = cov1, y = "Mean missing (%)") +
          theme(axis.text.x = element_text(angle = 25, hjust = 1), legend.position = "none")
      }
    })

    output$dist_density_raw <- renderPlot({
      dat <- data_reactive()
      feat <- input$dist_feature
      if (is.null(dat) || is.null(feat)) return(NULL)

      vals_vec <- if (identical(feat, "__all__")) {
        as.numeric(as.matrix(dat))
      } else if (feat %in% colnames(dat)) {
        dat[, feat]
      } else {
        return(NULL)
      }
      vals_vec <- vals_vec[is.finite(vals_vec)]
      if (length(vals_vec) == 0) return(NULL)

      ggplot(data.frame(value = vals_vec), aes(x = value)) +
        geom_density(fill = "#72bcd4", alpha = 0.6) +
        labs(x = if (identical(feat, "__all__")) "All feature intensities" else feat, y = "Density", title = "Before transformation")
    })

    output$dist_density_trans <- renderPlot({
      dat <- data_reactive()
      feat <- input$dist_feature
      trans <- input$dist_transform
      scale_opt <- input$dist_scale
      if (is.null(dat) || is.null(feat) || is.null(trans)) return(NULL)

      vals_vec <- if (identical(feat, "__all__")) {
        as.numeric(as.matrix(dat))
      } else if (feat %in% colnames(dat)) {
        dat[, feat]
      } else {
        return(NULL)
      }
      vals_vec <- vals_vec[is.finite(vals_vec)]
      if (length(vals_vec) == 0) return(NULL)

      # Transformation
      if (trans == "log10") {
        vals_vec <- vals_vec[vals_vec > 0]
        if (length(vals_vec) == 0) return(NULL)
        vals_vec <- log10(vals_vec)
      } else if (trans == "log2") {
        vals_vec <- vals_vec[vals_vec > 0]
        if (length(vals_vec) == 0) return(NULL)
        vals_vec <- log2(vals_vec)
      } else if (trans == "sqrt") {
        vals_vec <- vals_vec[vals_vec >= 0]
        vals_vec <- sqrt(vals_vec)
      }

      # Scaling
      if (!is.null(scale_opt) && scale_opt %in% c("autoscale", "pareto")) {
        mu <- mean(vals_vec, na.rm = TRUE)
        sdv <- stats::sd(vals_vec, na.rm = TRUE)
        if (is.na(sdv) || sdv == 0) return(NULL)
        if (scale_opt == "autoscale") {
          vals_vec <- (vals_vec - mu) / sdv
        } else if (scale_opt == "pareto") {
          vals_vec <- (vals_vec - mu) / sqrt(sdv)
        }
      }

      label_suffix <- paste0(
        if (trans != "None") paste0(trans) else "",
        if (!is.null(scale_opt) && scale_opt != "none") paste0(if (trans != "None") ", " else "", scale_opt) else ""
      )

      ggplot(data.frame(value = vals_vec), aes(x = value)) +
        geom_density(fill = "#3c8dbc", alpha = 0.6) +
        labs(
          x = paste0(
            if (identical(feat, "__all__")) "All feature intensities" else feat,
            if (nchar(label_suffix)) paste0(" (", label_suffix, ")") else ""
          ),
          y = "Density",
          title = "After transformation/scaling"
        )
    })

    output$dist_box <- renderPlot({
      dat <- data_reactive()
      sinfo <- sample_info_reactive()
      feat <- input$dist_feature
      covar <- input$dist_covariate
      trans <- input$dist_transform
      scale_opt <- input$dist_scale

      if (is.null(dat) || is.null(sinfo) || is.null(feat) || is.null(covar)) return(NULL)
      if (!covar %in% colnames(sinfo)) return(NULL)
      validate(need(!identical(feat, "__all__"), "Select an individual feature for the box plot."))
      if (!feat %in% colnames(dat)) return(NULL)

      df <- data.frame(
        Sample.name = rownames(dat),
        value = dat[, feat]
      )

      if (trans == "log10") {
        df <- df %>% mutate(value = ifelse(value > 0, log10(value), NA_real_))
      } else if (trans == "log2") {
        df <- df %>% mutate(value = ifelse(value > 0, log2(value), NA_real_))
      } else if (trans == "sqrt") {
        df <- df %>% mutate(value = ifelse(value >= 0, sqrt(value), NA_real_))
      }

      if (!is.null(scale_opt) && scale_opt %in% c("autoscale", "pareto")) {
        mu <- mean(df$value, na.rm = TRUE)
        sdv <- stats::sd(df$value, na.rm = TRUE)
        df <- df %>% mutate(
          value = if (!is.na(sdv) && sdv != 0) {
            if (scale_opt == "autoscale") (value - mu) / sdv else (value - mu) / sqrt(sdv)
          } else {
            NA_real_
          }
        )
      }

      df <- df %>% left_join(sinfo, by = "Sample.name")

      ggplot(df, aes_string(x = covar, y = "value", fill = covar)) +
        geom_boxplot(alpha = 0.7) +
        labs(
          x = covar,
          y = paste0(
            feat,
            if (trans == "None" && (is.null(scale_opt) || scale_opt == "none")) "" else
              paste0(" (",
                paste(
                  c(if (trans != "None") trans else NULL, if (!is.null(scale_opt) && scale_opt != "none") scale_opt else NULL),
                  collapse = ", "
                ),
              ")")
          ),
          title = paste0("Box plot of ", feat)
        ) +
        theme(axis.text.x = element_text(angle = 25, hjust = 1))
    })

    output$miss_heatmap <- renderPlot({
      dat <- data_reactive()
      sinfo <- sample_info_reactive()
      cov1 <- input$miss_cov1
      cov2 <- input$miss_cov2
      feat <- input$miss_feature

      if (is.null(dat) || is.null(sinfo) || is.null(cov1) || !cov1 %in% colnames(sinfo)) return(NULL)

      # Compute missing indicator for selected feature(s)
      miss_vec <- if (identical(feat, "__all__")) {
        rowMeans(is.na(dat) | dat == 0, na.rm = TRUE)
      } else if (feat %in% colnames(dat)) {
        as.numeric(is.na(dat[, feat]) | dat[, feat] == 0)
      } else {
        return(NULL)
      }

      df <- data.frame(Sample.name = rownames(dat), missing_rate = miss_vec)
      df <- df %>% left_join(sinfo, by = "Sample.name")

      if (!is.null(cov2) && nzchar(cov2) && cov2 %in% colnames(df)) {
        summary <- df %>%
          group_by(.data[[cov1]], .data[[cov2]]) %>%
          summarise(`Missing rate` = mean(missing_rate, na.rm = TRUE), Samples = n(), .groups = "drop")

        ggplot(summary, aes_string(x = cov1, y = cov2, fill = "`Missing rate`")) +
          geom_tile(color = "white") +
          geom_text(aes(label = sprintf("%.1f%%", 100 * `Missing rate`)), size = 3) +
          scale_fill_gradient(low = "#f0f6ff", high = "#1f78b4") +
          labs(x = cov1, y = cov2, fill = "Missing %", title = "Missingness heatmap")
      } else {
        summary <- df %>%
          group_by(.data[[cov1]]) %>%
          summarise(`Missing rate` = mean(missing_rate, na.rm = TRUE), Samples = n(), .groups = "drop")

        ggplot(summary, aes_string(x = cov1, y = "`Missing rate`", fill = cov1)) +
          geom_col(alpha = 0.8) +
          labs(x = cov1, y = "Missing proportion", title = "Missingness by group") +
          scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
          theme(axis.text.x = element_text(angle = 25, hjust = 1), legend.position = "none")
      }
    })

    output$miss_table <- renderDataTable({
      dat <- data_reactive()
      sinfo <- sample_info_reactive()
      cov1 <- input$miss_cov1
      cov2 <- input$miss_cov2
      feat <- input$miss_feature

      if (is.null(dat) || is.null(sinfo) || is.null(cov1) || !cov1 %in% colnames(sinfo)) return(NULL)

      miss_vec <- if (identical(feat, "__all__")) {
        rowMeans(is.na(dat) | dat == 0, na.rm = TRUE)
      } else if (feat %in% colnames(dat)) {
        as.numeric(is.na(dat[, feat]) | dat[, feat] == 0)
      } else {
        return(NULL)
      }

      df <- data.frame(Sample.name = rownames(dat), missing_rate = miss_vec)
      df <- df %>% left_join(sinfo, by = "Sample.name")

      if (!is.null(cov2) && nzchar(cov2) && cov2 %in% colnames(df)) {
        tbl <- df %>%
          group_by(.data[[cov1]], .data[[cov2]]) %>%
          summarise(
            Samples = n(),
            `Mean missing (%)` = round(mean(missing_rate, na.rm = TRUE) * 100, 1),
            `Median missing (%)` = round(stats::median(missing_rate, na.rm = TRUE) * 100, 1),
            .groups = "drop"
          )
      } else {
        tbl <- df %>%
          group_by(.data[[cov1]]) %>%
          summarise(
            Samples = n(),
            `Mean missing (%)` = round(mean(missing_rate, na.rm = TRUE) * 100, 1),
            `Median missing (%)` = round(stats::median(missing_rate, na.rm = TRUE) * 100, 1),
            .groups = "drop"
          )
      }

      DT::datatable(
        tbl,
        options = list(pageLength = 10, scrollX = TRUE, autoWidth = TRUE),
        rownames = FALSE,
        filter = "top"
      )
    })

    output$outlier_pca <- renderPlotly({
      dat <- data_reactive()
      sinfo <- sample_info_reactive()
      color_by <- input$outlier_pca_color

      if (is.null(dat) || ncol(dat) < 2 || is.null(sinfo) || is.null(color_by) || !color_by %in% colnames(sinfo)) {
        return(NULL)
      }

      sinfo <- sinfo[match(rownames(dat), sinfo$Sample.name), , drop = FALSE]

      complete_idx <- complete.cases(dat)
      dat_complete <- dat[complete_idx, , drop = FALSE]
      sinfo_complete <- sinfo[complete_idx, , drop = FALSE]
      if (nrow(dat_complete) < 2) return(NULL)

      pc <- prcomp(dat_complete, scale. = TRUE)
      scores <- as.data.frame(pc$x[, 1:2])
      scores$group <- sinfo_complete[[color_by]]
      scores$Sample <- rownames(dat_complete)

      p <- ggplot(scores, aes(x = PC1, y = PC2, color = group, group = group, text = Sample)) +
        geom_point(alpha = 0.8) +
        stat_ellipse(level = 0.95, linewidth = 0.5) +
        labs(title = "PCA (PC1 vs PC2)", color = color_by)

      ggplotly(p, tooltip = c("text", "x", "y", "colour"))
    })

    output$outlier_box <- renderPlotly({
      dat <- data_reactive()
      sinfo <- sample_info_reactive()
      feat <- input$outlier_box_feature
      group_var <- input$outlier_box_group

      if (is.null(dat) || is.null(sinfo) || is.null(feat) || is.null(group_var)) return(NULL)
      if (!feat %in% colnames(dat) || !group_var %in% colnames(sinfo)) return(NULL)

      df <- data.frame(
        Sample = rownames(dat),
        value = dat[, feat]
      ) %>%
        left_join(sinfo, by = c("Sample" = "Sample.name"))

      # Build combined box + jittered points for better hoverability
      levels_grp <- unique(df[[group_var]])
      df$x_num <- match(df[[group_var]], levels_grp)
      set.seed(123) # stable jitter within session for hover
      df$x_jit <- df$x_num + stats::runif(nrow(df), -0.15, 0.15)

      p <- plot_ly()
      p <- add_boxplot(
        p,
        data = df,
        x = ~x_num,
        y = ~value,
        name = group_var,
        boxpoints = "outliers",
        hoverinfo = "skip",
        marker = list(color = "rgba(0,0,0,0.25)")
      )

      p <- add_markers(
        p,
        data = df,
        x = ~x_jit,
        y = ~value,
        text = ~Sample,
        hovertemplate = paste(
          "Sample: %{text}<br>",
          paste0(group_var, ": %{customdata}<br>"),
          paste0(feat, ": %{y}<extra></extra>")
        ),
        customdata = df[[group_var]],
        marker = list(size = 7, opacity = 0.7, color = "#3c8dbc"),
        showlegend = FALSE
      )

      p %>% layout(
        title = paste0("Box plot of ", feat),
        xaxis = list(
          title = group_var,
          tickvals = seq_along(levels_grp),
          ticktext = levels_grp
        ),
        yaxis = list(title = feat)
      )
    })

    output$heatmap_plot <- renderPlotly({
      dat <- data_reactive()
      sinfo <- sample_info_reactive()
      strata <- input$heatmap_strata
      topn <- input$heatmap_topn
      do_scale <- isTRUE(input$heatmap_scale)

      if (is.null(dat) || ncol(dat) == 0 || nrow(dat) == 0) return(NULL)

      has_strata <- !is.null(sinfo) && !is.null(strata) && nzchar(strata) && strata %in% colnames(sinfo)
      dat_aligned <- dat

      if (has_strata) {
        sinfo <- sinfo[match(rownames(dat), sinfo$Sample.name), , drop = FALSE]
        grp <- sinfo[[strata]]
        # Aggregate samples by strata (mean per feature per group)
        agg <- t(sapply(split(seq_len(nrow(dat_aligned)), grp), function(idx) {
          colMeans(dat_aligned[idx, , drop = FALSE], na.rm = TRUE)
        }))
        dat_for_var <- agg
        x_labels <- rownames(agg)
        mat_base <- t(agg) # features x groups
        x_title <- strata
        x_angle <- -25
      } else {
        # No strata: keep samples
        dat_for_var <- dat_aligned
        x_labels <- rownames(dat_aligned)
        mat_base <- t(dat_aligned) # features x samples
        x_title <- "Samples"
        x_angle <- -45
      }

      vars <- apply(mat_base, 1, stats::var, na.rm = TRUE)
      vars[!is.finite(vars)] <- 0
      n_keep <- min(max(5, as.integer(if (is.null(topn)) 50 else topn)), length(vars))
      keep_feats <- names(sort(vars, decreasing = TRUE))[seq_len(n_keep)]
      mat <- mat_base[keep_feats, , drop = FALSE]

      if (do_scale) {
        mat <- t(apply(mat, 1, function(x) {
          s <- stats::sd(x, na.rm = TRUE)
          m <- mean(x, na.rm = TRUE)
          if (is.na(s) || s == 0) {
            rep(0, length(x))
          } else {
            (x - m) / s
          }
        }))
      }

      # Cluster features (rows) for ordering and dendrogram
      hc <- if (nrow(mat) > 1) hclust(dist(mat)) else NULL

      # If heatmaply is available, use it to show dendrogram; otherwise fallback to plain plotly heatmap
      if (requireNamespace("heatmaply", quietly = TRUE)) {
        return(
          heatmaply::heatmaply(
            mat,
            Rowv = if (!is.null(hc)) as.dendrogram(hc) else FALSE,
            Colv = FALSE,
            labRow = rownames(mat),
            labCol = x_labels,
            colors = colorRampPalette(c("#08306b", "#deebf7", "#67000d")),
            xlab = x_title,
            ylab = "Features",
            main = "Feature heatmap"
          )
        )
      }

      if (!is.null(hc)) {
        mat <- mat[hc$order, , drop = FALSE]
      }

      plot_ly(
        x = x_labels,
        y = rownames(mat),
        z = mat,
        type = "heatmap",
        colors = colorRamp(c("#08306b", "#deebf7", "#67000d")),
        hovertemplate = paste(
          "Feature: %{y}<br>",
          paste0(x_title, ": %{x}<br>"),
          "Value: %{z}<extra></extra>"
        )
      ) %>%
        layout(
          title = "Feature heatmap",
          xaxis = list(title = x_title, tickangle = x_angle),
          yaxis = list(title = "Features")
        )
    })

    output$pca_plot <- renderPlotly({
      dat <- data_reactive()
      sinfo <- sample_info_reactive()
      color_by <- input$pca_color_by

      if (is.null(dat) || ncol(dat) < 2 || is.null(sinfo) || is.null(color_by) || !color_by %in% colnames(sinfo)) {
        return(NULL)
      }

      # Ensure ordering alignment
      sinfo <- sinfo[match(rownames(dat), sinfo$Sample.name), , drop = FALSE]

      if (!color_by %in% colnames(sinfo)) return(NULL)

      if (exists("plot_PCA")) {
        p <- plot_PCA(
          x = dat,
          group = sinfo[[color_by]],
          xlim = NULL,
          ylim = NULL,
          print = FALSE
        )
        return(p)
      }

      pc <- prcomp(na.omit(dat), scale. = TRUE)
      scores <- as.data.frame(pc$x[, 1:2])
      scores$group <- sinfo[[color_by]][!is.na(sinfo[[color_by]])]
      plot_ly(scores, x = ~PC1, y = ~PC2, color = ~group, type = "scatter", mode = "markers")
    })

    output$feature_plot <- renderPlot({
      dat <- data_reactive()
      sinfo <- sample_info_reactive()
      feat <- input$feature
      color_by <- input$feature_color_by
      log10_tf <- isTRUE(input$log10)

      if (is.null(dat) || is.null(feat) || !feat %in% colnames(dat)) return(NULL)

      df <- data.frame(
        Sample.name = rownames(dat),
        value = dat[, feat]
      )

      if (!is.null(sinfo) && "Sample.name" %in% colnames(sinfo)) {
        df <- df %>% left_join(sinfo, by = "Sample.name")
      }

      if (log10_tf) {
        df <- df %>% mutate(value = log10(value))
      }

      if (!is.null(color_by) && color_by %in% colnames(df)) {
        ggplot(df, aes_string(x = color_by, y = "value", fill = color_by)) +
          geom_boxplot(alpha = 0.7) +
          labs(x = color_by, y = if (log10_tf) paste0("log10(", feat, ")") else feat)
      } else {
        ggplot(df, aes(y = value)) +
          geom_boxplot(fill = "#3c8dbc", alpha = 0.7) +
          labs(y = if (log10_tf) paste0("log10(", feat, ")") else feat, x = "")
      }
    })

  })
}
