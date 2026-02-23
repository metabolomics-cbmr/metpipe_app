rt_mapping_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    rebuild_mapping <- function() {
      ref_base <- vals$rt_mapping$ref
      excluded <- vals$rt_mapping$excluded_pairs
      if (is.null(excluded)) excluded <- integer(0)

      ref_filtered <- ref_base %>% dplyr::filter(!(pair %in% excluded))

      result_fit <- rt_mapping_predict(ref = ref_filtered,
                                       curve_type = vals$rt_mapping$curve_type)

      # Join predictions back to the full set so excluded rows remain visible
      full_result <- ref_base %>%
        dplyr::left_join(result_fit %>% dplyr::select(pair, RT.new, Predicted, diff), by = "pair", suffix = c(".orig", "")) %>%
        dplyr::mutate(
          RT.new = dplyr::coalesce(RT.new, RT.new.orig),
          diff = dplyr::coalesce(diff, RT.new - RT.old),
          Predicted_flag = dplyr::coalesce(as.logical(Predicted), FALSE),
          Predicted_label = dplyr::case_when(
            pair %in% excluded ~ "Removed",
            Predicted_flag ~ "TRUE",
            TRUE ~ "Original"
          )
        ) %>%
        dplyr::select(-RT.new.orig, -Predicted, -Predicted_flag) %>%
        dplyr::rename(Predicted = Predicted_label)

      vals$rt_mapping$keep <- result_fit
      vals$rt_mapping$result <- full_result
      vals$rt_mapping$exclude <- ref_base %>% dplyr::filter(pair %in% excluded)
    }

    #####--------------------------- Calculate RT mapping -------------------- #####

    output$download_rt_mapping_example <- downloadHandler(
      filename = function() {
        paste("rt_mapping_example", "xlsx", sep = ".")
      },
      
      content = function(file) {
        file.copy("example_data/Example_03_00_RT_mapping.xlsx", file)
      }
      
    )

    observeEvent(input$calc_rt_mapping, {
      withBusyIndicatorServer(session$ns("calc_rt_mapping"),{
        
        # Import
        ref.file <- input$rt_mapping_input$datapath

        ref <- rt_mapping(ref.file)

        vals$rt_mapping$ref <- ref
        vals$rt_mapping$curve_type <- input$rt_mapping_method
        vals$rt_mapping$excluded_pairs <- integer(0)

        rebuild_mapping()
        
      })
    })

    observeEvent(input$remove_pairs, {
      sel <- plotly::event_data("plotly_selected", source = "A")
      if (is.null(sel) || nrow(sel) == 0 || is.null(sel$key)) {
        showNotification("Select points on the plot (box or lasso) before removing.", type = "warning")
        return()
      }

      selected_pairs <- unique(as.integer(sel$key))
      selected_pairs <- selected_pairs[!is.na(selected_pairs)]
      if (length(selected_pairs) == 0) {
        showNotification("No valid points selected for removal.", type = "warning")
        return()
      }

      existing <- vals$rt_mapping$excluded_pairs
      if (is.null(existing)) existing <- integer(0)
      vals$rt_mapping$excluded_pairs <- unique(c(existing, selected_pairs))

      rebuild_mapping()
    })

    observeEvent(input$reset_pairs, {
      vals$rt_mapping$excluded_pairs <- integer(0)
      rebuild_mapping()
    })

    output$download_rt_mapping <- downloadHandler(
      filename = function() {
        paste("RT_prediction", "xlsx", sep = ".")
      },
      
      content = function(file) {
        
        wb <- createWorkbook()

        addWorksheet(wb, "prediction")
        writeData(wb, "prediction", vals$rt_mapping$result %>% select(-any_of("pair")))

        saveWorkbook(wb, file) 
        
      }
      
    )

    # observeEvent(input$save_rt,{
    #   withBusyIndicatorServer(session$ns("save_rt"),{
    #     
    #     vals$rt_mapping$ref.modi <- 
    #       vals$rt_mapping$ref.modi %>%
    #       filter(!delete)
    # 
    #   })
    # })

    output$rt_mapping_plotly <- renderPlotly({

      if (!is.null(vals$rt_mapping$keep)){
        
        data.rt <-
          vals$rt_mapping$keep %>%
          arrange(RT.old)

        data.rt.exclude <- vals$rt_mapping$exclude
        if (is.null(data.rt.exclude)) {
          data.rt.exclude <- data.rt[0, , drop = FALSE]
        }

        data.rt$Predicted <- as.logical(data.rt$Predicted)
        data.rt.orig <- data.rt %>% dplyr::mutate(Predicted = dplyr::coalesce(Predicted, FALSE)) %>% dplyr::filter(!Predicted)

        if (nrow(data.rt.orig) == 0) {
          return(NULL)
        }

        if (!"pair" %in% names(data.rt)) {
          data.rt$pair <- seq_len(nrow(data.rt))
        }
        if (!"pair" %in% names(data.rt.exclude)) {
          data.rt.exclude$pair <- seq_len(nrow(data.rt.exclude))
        }

        data.rt$Predicted <- as.logical(data.rt$Predicted)
        
        data.rt.exclude <- vals$rt_mapping$exclude

        if (vals$rt_mapping$curve_type == "gam") {
          k_val <- min(10, max(3, length(unique(data.rt$RT.old))))
          fit <- mgcv::gam(RT.new ~ s(RT.old, bs = "cs", k = k_val), data = data.rt, method = "REML")
          xs <- seq(min(data.rt$RT.old), max(data.rt$RT.old), length.out = 150)
          yfit <- predict(fit, newdata = data.frame(RT.old = xs), type = "response")
        } else {
          fit <- pracma::ppfit(data.rt$RT.old, 
                               data.rt$RT.new, 
                               xi = data.rt$RT.old,
                               method = vals$rt_mapping$curve_type)
          xs <- pracma::linspace(min(data.rt$RT.old), max(data.rt$RT.old), 100)
          yfit <- pracma::ppval(fit, xs)
        }
        
        data.fit <- data.frame(xs = xs, yfit = yfit)
        
        ggplotly(
          ggplot(data.rt.orig, aes(x = RT.old, y = RT.new, text = pair, key = pair)) +
            geom_point(size = 2.8, shape = 21, color = "black", fill = "#0072B2", alpha = 0.75) +
            geom_line(data = data.fit, aes(x = xs, y = yfit), color = "#999999", size = 1, alpha = 0.9, inherit.aes = FALSE) +
            geom_point(data = data.rt.exclude, aes(x = RT.old, y = RT.new), alpha = 0.3, 
                       shape = 21, fill = NA, color = "black", size = 2.5) +
            labs(x = paste0("RT old (", input$rt_unit, ")"),
                 y = paste0("RT new (", input$rt_unit, ")")) +
            theme_bw(),
          
          type = "scatter",
          mode = "markers",
          source = "A" 
        )
        
      }
    })

    ### Table
    output$rt_mapping_table <- renderDataTable({

      req(vals$rt_mapping$result)
      result <- vals$rt_mapping$result %>% select(-any_of("pair"))
      datatable(result)

    })
  })
}