##### Functions

prepare_output_tbl <-
  function( model, 
            p.adj.method = "BH",
            type = NULL ) {
    
    if ( type == "coef" ) {
      model <- result.limma$model
      p.adj.method <- "BH"
      
      coef <- model$coefficients
      p <- model$p.value
      p_adj <- apply( table_p, 2, p.adjust, method = p.adj.method)
      
      colnames(coef) <- paste0( colnames(coef), "_coef")
      colnames(p) <- paste0( colnames(p), "_p")
      colnames(p_adj) <- paste0( colnames(p_adj), "_p.adjust")
      
      tbl <- data.frame(cbind(coef, p, p_adj))
      tbl <- tbl[, order(colnames(tbl))] 
    }
       
    return(tbl)
  }

volcano_plot <-
  function( coef = NULL, p = NULL, p.threshold = 0.05) {
    
    data_plot <- 
      data.frame(cbind(coef, p)) %>%
      mutate( log_p = -log10(p),
              Significance = if_else( p < p.threshold, "Significant", "Non-significant") ) %>%
      rownames_to_column("Name")
    
    p <- ggplot(data_plot, aes( x = Coefficient, y = log_p, color = Significance, text = Name )) +
          geom_point(alpha = 0.5) +
          labs( x = "Coefficient",
                y = "-log10(p.value)") +
          theme_minimal()
    
    return(p)
  }

##### LM
observeEvent(input$lm_compute_btn, {
  withBusyIndicatorServer("lm_compute_btn", {
    
    independent.variables <- input$lm_independent_vars
    
    data.limma <- cbind(vals$datalist$loaded, vals$datalist$sample.info)
    
    result.limma <- 
      compute_lm_models_with_limma( x = data.limma,
                                 independent.variables = independent.variables,
                                 dependent.variables = colnames(vals$datalist$loaded),
                                 random.effect = NULL,
                                 formula = NULL,
                                 F.test = FALSE,
                                 scale.dependent.variables = TRUE,
                                 print.table1 = FALSE ) ## MODIFY ##
    
    vals$lm$result.limma <- result.limma
    vals$lm$independent  <- colnames(result.limma$model$coefficients)
    
    updateSelectInput(session, "lm_coef_show", choices = vals$lm$independent)
    
  })  
})

observeEvent(input$lm_coef_btn, {
  withBusyIndicatorServer("lm_coef_btn", {
    
    coef_tbl_select <- limma::topTable( vals$lm$result.limma$model, 
                                        coef = input$lm_coef_show, 
                                        number = Inf,
                                        p.value = input$lm_p_adj_thres,
                                        confint = TRUE,
                                        adjust.method = "BH" )
    
    coef_tbl_select <-
      coef_tbl_select %>%
        select( logFC, CI.L, CI.R, t, P.Value, adj.P.Val) %>%
        rename( Coefficient = logFC,
                CI.lower = CI.L,
                CI.upper = CI.R )
 
    vals$lm$coef_tbl_select$data <- coef_tbl_select
    vals$lm$coef_tbl_select$coef <- input$lm_coef_show

    coef_tbl_all <- limma::topTable( vals$lm$result.limma$model, 
                                     coef = input$lm_coef_show, 
                                     number = Inf,
                                     p.value = 1,
                                     confint = TRUE,
                                     adjust.method = "BH" )
    
    coef_tbl_all <-
      coef_tbl_all %>%
      select( logFC, CI.L, CI.R, t, P.Value, adj.P.Val) %>%
      rename( Coefficient = logFC,
              CI.lower = CI.L,
              CI.upper = CI.R )
    
    vals$lm$coef_tbl_all$data <- coef_tbl_all
    vals$lm$coef_tbl_all$coef <- input$lm_coef_show
  })
})

### Table
output$lm_coef_table <- renderDataTable(
  datatable( vals$lm$coef_tbl_select$data,
             caption = paste0("Table: Coefficient of ", vals$lm$coef_tbl_select$coef ))
)  

### Plot
output$lm_volcano_plot <- renderPlotly({
  
  req(vals$lm$coef_tbl_all)
  
  data <- vals$lm$coef_tbl_all$data
  coef_sel <- vals$lm$coef_tbl_all$coef
  
  coef <- data[, "Coefficient", drop = FALSE]

  p <- volcano_plot( coef = coef, 
                     p = data$adj.P.Val, 
                     p.threshold = 0.05) +
       ggtitle(coef_sel)
  return(p)  
})

observeEvent(input$lm_plot_btn, {
  withBusyIndicatorServer("lm_plot_btn", {
    
    independent.variables <- vals$lm$independent
    met <- input$lm_plot_met
    
    coefs <- apply( data.frame(2:length(independent.variables)), 1,
                    function(x) { limma::topTable(vals$lm$result.limma$model, 
                                                  coef = x,
                                                  number = Inf)[met,] }
    )
    
    vals$lm$coef_plot$data <- cbind( coef = independent.variables[ 2:length(independent.variables) ], 
                                     data.table::rbindlist(coefs) )
    vals$lm$coef_plot$met <- met
    
  })
})

output$lm_coef_plot <- renderPlotly({
  
  req(vals$lm$coef_plot)
  
  p_title <- paste0("Coefficient importance for ", vals$lm$coef_plot$met )
  
  p <- ggplot(vals$lm$coef_plot$data, aes(x = coef, y = abs(t))) +
                geom_bar( stat = "identity", alpha = 0.7) +
                labs( x = "Coefficient", y = "Importance") +
                theme_minimal() +
                ggtitle(p_title)
  return(p)
})

observeEvent(input$lm_heatmap_btn, {
  withBusyIndicatorServer("lm_heatmap_btn", {
    
    coefs <- data.frame(vals$lm$result.limma$model$coefficients)[ , -1] %>%
      rownames_to_column("Name") %>%
      gather( Variable, Value, -Name ) 
    
    vals$lm$coefs_heatmap <- coefs
    
  })
})

output$lm_heatmap <- renderPlotly({
  
  req(vals$lm$coefs_heatmap)
  
  p <- ggplot( vals$lm$coefs_heatmap, aes( x = Variable, y = Name, fill = Value, text = Name )) +
    geom_tile(colour="white",size=0.2, alpha = 0.8) +
    scale_fill_distiller(palette = "RdBu") +
    labs( x = "Variable",
          y = "Metabolite",
          fill = "Coefficient",
          title = "Heatmap of coefficients")
  
  return(p)
})

### Reset
observeEvent(input$lm_reset_btn, {
  withBusyIndicatorServer("lm_reset_btn", {
    vals$lm <- list()
    update_inputs(session)
  })
})

### Download
output$download_lm_coef_tbl <- downloadHandler(
  filename = function() {
    paste("LM_coefficient_table_", Sys.Date(), ".csv", sep = "")
  }, 
  content = function(file) {
    
    coef_tbl_export <- prepare_output_tbl( model = vals$lm$result.limma$model,
                                           type = "coef") 
    
    output <- cbind(Name = rownames(coef_tbl_export), coef_tbl_export)
    write.table(output, sep = ";", row.names = FALSE, file = file)
  })


##### LMM
observeEvent(input$lmm_compute_btn, {
  withBusyIndicatorServer("lmm_compute_btn", {
    
    independent.variables <- input$lmm_independent_vars
    random.effect <- input$lmm_random_vars
    
    data.limma <- cbind(vals$datalist$loaded, vals$datalist$sample.info)
    
    result.limma <- 
      compute_lm_models_with_limma( x = data.limma,
                                 independent.variables = independent.variables,
                                 dependent.variables = colnames(vals$datalist$loaded),
                                 random.effect = random.effect,
                                 formula = NULL,
                                 F.test = FALSE,
                                 scale.dependent.variables = TRUE,
                                 print.table1 = FALSE ) ## MODIFY ##
    
    vals$lmm$result.limma <- result.limma
    vals$lmm$independent  <- colnames(result.limma$model$coefficients)
    
    updateSelectInput(session, "lmm_coef_show", choices = vals$lmm$independent)
    
  })  
})

observeEvent(input$lmm_coef_btn, {
  withBusyIndicatorServer("lmm_coef_btn", {
    
    coef_tbl_select <- limma::topTable( vals$lmm$result.limma$model, 
                                        coef = input$lmm_coef_show, 
                                        number = Inf,
                                        p.value = input$lmm_p_adj_thres,
                                        confint = TRUE,
                                        adjust.method = "BH" ) 
    
    coef_tbl_select <-
      coef_tbl_select %>%
      select( logFC, CI.L, CI.R, t, P.Value, adj.P.Val) %>%
      rename( Coefficient = logFC,
              CI.lower = CI.L,
              CI.upper = CI.R )

    vals$lmm$coef_tbl_select$data <- coef_tbl_select
    vals$lmm$coef_tbl_select$coef <- input$lmm_coef_show

    
    coef_tbl_all <- limma::topTable( vals$lmm$result.limma$model, 
                                     coef = input$lmm_coef_show, 
                                     number = Inf,
                                     p.value = 1,
                                     confint = TRUE,
                                     adjust.method = "BH" )
    
    coef_tbl_all <-
      coef_tbl_all %>%
      select( logFC, CI.L, CI.R, t, P.Value, adj.P.Val) %>%
      rename( Coefficient = logFC,
              CI.lower = CI.L,
              CI.upper = CI.R )
    
    vals$lmm$coef_tbl_all$data <- coef_tbl_all
    vals$lmm$coef_tbl_all$coef <- input$lmm_coef_show
  })
})

### Table
output$lmm_coef_table <- renderDataTable(
  datatable(vals$lmm$coef_tbl_select$data,
            caption = paste0("Table: Coefficient of ", vals$lmm$coef_tbl_select$coef ))
)  

### Plot
output$lmm_volcano_plot <- renderPlotly({
  
  req(vals$lmm$coef_tbl_all)
  
  data <- vals$lmm$coef_tbl_all$data
  coef_sel <- vals$lmm$coef_tbl_all$coef
  
  coef <- data[, "Coefficient", drop = FALSE]
  
  p <- volcano_plot( coef = coef, 
                     p = data$adj.P.Val, 
                     p.threshold = 0.05) +
    ggtitle(coef_sel)
  return(p)  
})

observeEvent(input$lmm_plot_btn, {
  withBusyIndicatorServer("lmm_plot_btn", {
    
    independent.variables <- vals$lmm$independent
    met <- input$lmm_plot_met
    
    coefs <- apply( data.frame(2:length(independent.variables)), 1,
                    function(x) { limma::topTable(vals$lmm$result.limma$model, 
                                                  coef = x,
                                                  number = Inf,
                                                  confint = TRUE)[met,] }
    )
    
    vals$lmm$coef_plot$data <- cbind( coef = independent.variables[ 2:length(independent.variables) ], 
                                      data.table::rbindlist(coefs) )
    vals$lmm$coef_plot$met <- met

  })
})

output$lmm_coef_plot <- renderPlotly({

  req(vals$lmm$coef_plot)

  p_title <- paste0("Coefficient importance for ", vals$lmm$coef_plot$met )
  
  p <- ggplot(vals$lmm$coef_plot$data, aes(x = coef, y = abs(t))) +
    geom_bar( stat = "identity", alpha = 0.7) +
    labs( x = "Coefficient", y = "Importance") +
    theme_minimal() +
    ggtitle(p_title)
  return(p)
})

observeEvent(input$lmm_heatmap_btn, {
  withBusyIndicatorServer("lmm_heatmap_btn", {
    
    coefs <- data.frame(vals$lmm$result.limma$model$coefficients)[ , -1] %>%
      rownames_to_column("Name") %>%
      gather( Variable, Value, -Name ) 
    
    vals$lmm$coefs_heatmap <- coefs
    
  })
})

output$lmm_heatmap <- renderPlotly({
  
  req(vals$lmm$coefs_heatmap)
  
  p <- ggplot( vals$lmm$coefs_heatmap, aes( x = Variable, y = Name, fill = Value, text = Name )) +
    geom_tile(colour="white",size=0.2, alpha = 0.8) +
    scale_fill_distiller(palette = "RdBu") +
    labs( x = "Variable",
          y = "Metabolite",
          fill = "Coefficient",
          title = "Heatmap of coefficients")
  
  return(p)
})

### Reset
observeEvent(input$lmm_reset_btn, {
  withBusyIndicatorServer("lmm_reset_btn", {
    vals$lmm <- list()
    update_inputs(session)
  })
})

### Download
output$download_lmm_coef_tbl <- downloadHandler(
  filename = function() {
    paste("LMM_coefficient_table_", Sys.Date(), ".csv", sep = "")
  }, 
  content = function(file) {
    
    coef_tbl_export <- prepare_output_tbl( model = vals$lm$result.limma$model,
                                           type = "coef") 
    
    output <- cbind(Name = rownames(coef_tbl_export), coef_tbl_export)
    write.table(output, sep = ";", row.names = FALSE, file = file)
  })

##### ANOVA
observeEvent(input$anova_compute_btn, {
  withBusyIndicatorServer("anova_compute_btn", {
    
    group.variables <- input$anova_group_vars

    data.limma <- cbind(vals$datalist$loaded, vals$datalist$sample.info)
    
    result.limma <- 
      compute_lm_models_with_limma( x = data.limma,
                                        group.variables = group.variables,
                                        independent.variables = NULL,
                                        dependent.variables = colnames(vals$datalist$loaded),
                                        random.effect = NULL,
                                        formula = NULL,
                                        F.test = TRUE,
                                        scale.dependent.variables = TRUE,
                                        print.table1 = FALSE ) ## MODIFY ##
    
    vals$anova$result.limma <- result.limma
    
  })  
})

observeEvent(input$anova_f_test_btn, {
  withBusyIndicatorServer("anova_f_test_btn", {
    
    result.limma <- vals$anova$result.limma
    
    group_selected <- grep( x = colnames(result.limma$model$coefficients),
                             pattern = paste0("^", "Factors_") )
    
    coef_tbl_select <- limma::topTable( result.limma$model,
                                        coef = group_selected,
                                        number = Inf,
                                        p.value = input$anova_p_adj_thres,
                                        adjust.method = "BH" )
    # coef_tbl_all <-
    #   coef_tbl_all %>%
    #   select( logFC, CI.L, CI.R, t, P.Value, adj.P.Val) %>%
    #   rename( Coefficient = logFC,
    #           CI.lower = CI.L,
    #           CI.upper = CI.R )
    
    vals$anova$group_selected <- group_selected
    vals$anova$coef_tbl_select <- coef_tbl_select
    
    if ( length(group_selected) == 1 ) {
      
      colnames(coef_tbl_select)[1] <- colnames(result.limma$model$coefficients)[group_selected]
      
    } else if ( length(group_selected) > 1) {
      
      # F test
      result.limma <- 
        compute_lm_F_test_with_limma( x = result.limma,
                                      p.adj.threshold = 1)
      
      # Post hoc pairwise comparisons
      result.limma <-
        compute_lm_post_hoc_test_with_limma( x = result.limma,
                                             p.adj.threshold = 1)
      
      contrasts <- colnames(result.limma$result.post.hoc.test$coefficients)
      mets <- rownames(vals$anova$result.limma$data$object)
        
      vals$anova$result.limma <- result.limma
      vals$anova$contrasts <- contrasts
      
      updateSelectInput(session, "anova_contrast", choices = contrasts )
      updateSelectInput(session, "anova_plot_met", choices = mets )
      
    }
    
  })
})

observeEvent(input$anova_post_hoc_btn, {
  withBusyIndicatorServer("anova_post_hoc_btn", {
    
    contrast_tbl <- limma::topTable( vals$anova$result.limma$result.post.hoc.test,
                                     coef = input$anova_contrast,
                                     number = Inf,
                                     p.value = input$anova_p_adj_thres_post,
                                     adjust.method = "BH" ) %>%
                      rename( Coefficient = logFC )
    
    # coef_tbl_all <-
    #   coef_tbl_all %>%
    #   select( logFC, CI.L, CI.R, t, P.Value, adj.P.Val) %>%
    #   rename( Coefficient = logFC,
    #           CI.lower = CI.L,
    #           CI.upper = CI.R )
    
    vals$anova$contrast_tbl <- contrast_tbl
    vals$anova$contrast_sel <- input$anova_contrast
    
  })
})

### Table
output$anova_coef_table <- renderDataTable(
  datatable( vals$anova$coef_tbl_select,
             caption = "Overall F test" )
)  

output$anova_contrast_table <- renderDataTable(
  datatable( vals$anova$contrast_tbl,
             caption = paste0("Table: Coefficient of ", vals$anova$contrast_sel ))
)

### Heatmap
observeEvent(input$anova_heatmap_btn, {
  withBusyIndicatorServer("anova_heatmap_btn", {

    if ( length(vals$anova$group_selected) == 1 ) {
      
      coefs <- data.frame(vals$anova$result.limma$model$coefficients)[, -1, drop = FALSE] %>%
        rownames_to_column("Name") %>%
        gather( Variable, Value, -Name )
      
    } else {
      
      coefs <- data.frame(vals$anova$result.limma$result.post.hoc.test$coefficients) %>%
        rownames_to_column("Name") %>%
        gather( Variable, Value, -Name)
      
    }
    
    vals$anova$coefs_heatmap <- coefs
    
  })
})

output$anova_heatmap <- renderPlotly({
  
  req(vals$anova$coefs_heatmap)
  
  p <- ggplot( vals$anova$coefs_heatmap, aes( x = Variable, y = Name, fill = Value, text = Name )) +
    geom_tile(colour="white",size=0.2, alpha = 0.8) +
    scale_fill_distiller(palette = "RdBu") +
    labs( x = "Variable",
          y = "Metabolite",
          fill = "Coefficient",
          title = "Heatmap of contrasts")
  
  return(p)
})

### Group plot
observeEvent(input$anova_plot_btn, {
  withBusyIndicatorServer("anova_plot_btn", {
  
  met <- input$anova_plot_met
  type_input <- input$anova_plot_type
  
  if      (type_input == "Box plot") { type <- "box" }
  else if (type_input == "Violin plot") { type <- "violin" }
  else if (type_input == "Swarm plot") { type <- "swarm" }
  
  p <- lm_single_plot_from_limma( x = vals$anova$result.limma,
                                  met = met,
                                  type = type,
                                  print = FALSE )
  
  vals$anova$group_plot <- p
    
  })
})

output$anova_group_plot <- renderPlotly({
  
  vals$anova$group_plot
  
})

### Reset
observeEvent(input$anova_reset_btn, {
  withBusyIndicatorServer("anova_reset_btn", {
    vals$anova <- list()
    update_inputs(session)
  })
})

### Download
output$download_anova_coef_tbl <- downloadHandler(
  filename = function() {
    paste("ANOVA_coefficient_table_", Sys.Date(), ".csv", sep = "")
  }, 
  content = function(file) {
    coef_tbl_export <- limma::topTable( vals$anova$result.limma$model, 
                                        coef = input$anova_coef_show, 
                                        number = Inf,
                                        p.value = input$anova_p_adj_thres
    )    
    output <- cbind(Name = rownames(coef_tbl_export), coef_tbl_export)
    write.table(output, sep = ";", row.names = FALSE, file = file)
  })



##### ANCOVA
observeEvent(input$ancova_compute_btn, {
  withBusyIndicatorServer("ancova_compute_btn", {
    
    group.variables <- input$ancova_group_vars
    covariate.variables <- input$ancova_covariates
    
    data.limma <- cbind(vals$datalist$loaded, vals$datalist$sample.info)
    
    result.limma <- 
      compute_lm_models_with_limma( x = data.limma,
                                        group.variables = group.variables,
                                        independent.variables = covariate.variables,
                                        dependent.variables = colnames(vals$datalist$loaded),
                                        random.effect = NULL,
                                        formula = NULL,
                                        F.test = TRUE,
                                        scale.dependent.variables = TRUE,
                                        print.table1 = FALSE ) ## MODIFY ##
    
    vals$ancova$result.limma <- result.limma

  })  
})

observeEvent(input$ancova_f_test_btn, {
  withBusyIndicatorServer("ancova_f_test_btn", {
    
    result.limma <- vals$ancova$result.limma
    
    group_selected <- grep( x = colnames(result.limma$model$coefficients),
                             pattern = paste0("^", "Factors_") )
    
    coef_tbl_select <- limma::topTable( result.limma$model,
                                        coef = group_selected,
                                        number = Inf,
                                        p.value = input$ancova_p_adj_thres,
                                        adjust.method = "BH" )
    
    if ( length(group_selected) == 1 ) {
      
      colnames(coef_tbl_select)[1] <- colnames(result.limma$model$coefficients)[group_selected]
      
    }
    
    vals$ancova$group_selected <- group_selected
    vals$ancova$coef_tbl_select <- coef_tbl_select
    
    if ( length(group_selected) > 1) {
      
      # F test
      result.limma <- 
        compute_lm_F_test_with_limma( x = result.limma,
                                      p.adj.threshold = 1)
      
      # Post hoc pairwise comparisons
      result.limma <-
        compute_lm_post_hoc_test_with_limma( x = result.limma,
                                             p.adj.threshold = 1)
      
      contrasts <- colnames(result.limma$result.post.hoc.test$coefficients)
      mets <- rownames(vals$ancova$result.limma$data$object)
      
      vals$ancova$result.limma <- result.limma
      vals$ancova$contrasts <- contrasts
      
      updateSelectInput(session, "ancova_contrast", choices = contrasts )
      updateSelectInput(session, "ancova_plot_met", choices = mets ) 
      
    }
    
  })
})

observeEvent(input$ancova_post_hoc_btn, {
  withBusyIndicatorServer("ancova_post_hoc_btn", {
    
    contrast_tbl <- limma::topTable( vals$ancova$result.limma$result.post.hoc.test,
                                     coef = input$ancova_contrast,
                                     number = Inf,
                                     p.value = input$ancova_p_adj_thres_post,
                                     adjust.method = "BH" ) %>%
                      rename( Coefficient = logFC ) 
    
    vals$ancova$contrast_tbl <- contrast_tbl
    vals$ancova$contrast_sel <- input$ancova_contrast
    
  })
})

### Table
output$ancova_coef_table <- renderDataTable(
  datatable( vals$ancova$coef_tbl_select,
             caption = "Overall F test" )
)  

output$ancova_contrast_table <- renderDataTable(
  datatable( vals$ancova$contrast_tbl,
             caption = paste0("Table: Coefficient of ", vals$ancova$contrast_sel ))
)

observeEvent(input$ancova_heatmap_btn, {
  withBusyIndicatorServer("ancova_heatmap_btn", {
    
    if ( length(vals$ancova$group_selected) == 1 ) {
      
      coefs <- data.frame(vals$ancova$result.limma$model$coefficients)[, -1, drop = FALSE] %>%
        rownames_to_column("Name") %>%
        gather( Variable, Value, -Name )
      
    } else {
      
      coefs <- data.frame(vals$ancova$result.limma$result.post.hoc.test$coefficients) %>%
        rownames_to_column("Name") %>%
        gather( Variable, Value, -Name)
      
    }
    
    vals$ancova$coefs_heatmap <- coefs
    
  })
})

output$ancova_heatmap <- renderPlotly({
  
  req(vals$ancova$coefs_heatmap)
  
  p <- ggplot( vals$ancova$coefs_heatmap, aes( x = Variable, y = Name, fill = Value, text = Name )) +
    geom_tile(colour="white",size=0.2, alpha = 0.8) +
    scale_fill_distiller(palette = "RdBu") +
    labs( x = "Variable",
          y = "Metabolite",
          fill = "Coefficient",
          title = "Heatmap of contrasts")
  
  return(p)
})

### Group plot
observeEvent(input$ancova_plot_btn, {
  withBusyIndicatorServer("ancova_plot_btn", {
    
    met <- input$ancova_plot_met
    type_input <- input$ancova_plot_type
    
    if      (type_input == "Box plot") { type <- "box" }
    else if (type_input == "Violin plot") { type <- "violin" }
    else if (type_input == "Swarm plot") { type <- "swarm" }
    
    p <- lm_single_plot_from_limma( x = vals$ancova$result.limma,
                                    met = met,
                                    type = type,
                                    print = FALSE )
    
    vals$ancova$group_plot <- p
    
  })
})

output$ancova_group_plot <- renderPlotly({
  
  vals$ancova$group_plot
  
})

### Reset
observeEvent(input$ancova_reset_btn, {
  withBusyIndicatorServer("ancova_reset_btn", {
    vals$ancova <- list()
    update_inputs(session)
  })
})

### Download
output$download_ancova_coef_tbl <- downloadHandler(
  filename = function() {
    paste("ANCOVA_coefficient_table_", Sys.Date(), ".csv", sep = "")
  }, 
  content = function(file) {
    coef_tbl_export <- limma::topTable( vals$ancova$result.limma$model, 
                                        coef = input$ancova_coef_show, 
                                        number = Inf,
                                        p.value = input$ancova_p_adj_thres
    )    
    output <- cbind(Name = rownames(coef_tbl_export), coef_tbl_export)
    write.table(output, sep = ";", row.names = FALSE, file = file)
  })
