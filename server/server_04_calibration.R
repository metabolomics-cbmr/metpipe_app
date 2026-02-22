
#####--------------------------- Generate sample lsit -------------------- #####

output$download_calibration_example <- downloadHandler(
  filename = function() {
    paste("calibration_example", "xlsx", sep = ".")
  },
  
  content = function(file) {
    file.copy("example_data/Example_04_00_PT_calibration.xlsx", file)
  }
  
)

observeEvent(input$calc_calib_curve, {
  withBusyIndicatorServer("calc_calib_curve",{
    
  # Import
  file <- input$calibration_input$datapath

  cali <-
    read.xlsx( file, sheet = 1) %>%
    mutate(Identity = trimws(Identity))
  
  cont <-
    read.xlsx( file, sheet = 2) %>%
    mutate(Identity = trimws(Identity))
  
  # Normalize with internal standards
  
  cali.peak <-
    cali %>%
    filter(substr(Identity, 1, 2) != "IS") %>%
    column_to_rownames("Identity")
  
  ### Impute missings in cali
  cali.imputed <-
    apply(cali.peak, 1, function(x){
      
      miss <- which( is.na(x) | x <= 0 )
      
      if (sum(miss) > 0) {
        x[ miss ] <- min(x, na.rm = TRUE)/5
      }
      return(x)
    }) %>%
    t() %>%
    as.data.frame()
  
  cali.peak <- cali.imputed
  
  if (input$norm.is){
    cali.is <-
      cali %>%
      filter(substr(Identity, 1, 2) == "IS") %>%
      column_to_rownames("Identity")
    
    x.norm <-
      normalize_with_is(
        cali.peak,
        cali.is
      )  
    
    is.name <- rownames(cali.is)
    updateSelectInput(session, "choose_is", choices = is.name)
    
  } else {
    
    x.norm <-
      cali.peak %>%
      rownames_to_column("Identity") %>%
      mutate(Normalizer = "None") %>%
      relocate(Normalizer, .after = "Identity")
    
    updateSelectInput(session, "choose_is", choices = "None")
    
  } 
  
  # Compute calibration curve
  result <- 
    compute_calib_curve( raw.file = x.norm,
                         concentration.file = cont,
                         dilution.nr = input$dilution_nr,
                         k = NULL, # If specify k, it should be a vector and each element indicates the smoothness of each curve. e.g. c(5,5,6)
                         choose.normalizer = FALSE
    )
  
  vals$calibration$result <- result

  ## Choose best model
  result.choose <-
    choose_normalizer_from_calibration( mods = result$mods,
                                        devis = result$devis,
                                        k = result$k)
  
  
  vals$calibration$result.choose <- result.choose 
  
  calib.name <- names(result$mod)
  updateSelectInput(session, "check_calib_curve", choices = calib.name)
  
  # Create temporary list for modification
  vals$calibration$result.choose.modi <- result.choose 
  vals$calibration$result.modi <- result # Press save then modifications goes to result.modi
  
  keep <- lapply( names(result$data),
                  function(x){
                    b <- lapply( names(result$data[[x]]),
                                 function(y){
                                   result$data[[x]][[y]] %>%
                                     mutate(delete = FALSE)
                                 })
                    names(b) <- names(result$data[[x]])
                    return(b)
                  })
  names(keep) <- names(result$data)
  
  exclude <- lapply( names(result$data),
                  function(x){
                    b <- lapply( names(result$data[[x]]),
                                 function(y){
                                   result$data[[x]][[y]][FALSE, ]
                                 })
                    names(b) <- names(result$data[[x]])
                    return(b)
                  })
  names(exclude) <- names(result$data)
  
  vals$calibration$temp <- result
  vals$calibration$temp$model <- result$mods
  vals$calibration$temp$keep.ini <- keep
  vals$calibration$temp$keep <- keep
  vals$calibration$temp$exclude.ini <- exclude
  vals$calibration$temp$exclude <- exclude
  vals$calibration$temp$k.i <- result$k
  vals$calibration$temp$deviance <- result$devis   
  
  selection <- result$devis 
  selection[,] <- FALSE
  
  vals$calibration$temp$selection.ini <- selection  
  vals$calibration$temp$selection <- selection 
  
  vals$calibration$result.modi$selection <- selection
  })
})

observeEvent(input$calc_concentrations, {
  withBusyIndicatorServer("calc_concentrations",{
    

    # Import
    file <- input$peak_calib_input$datapath
    
    cali <-
      read.xlsx( file, sheet = 1) %>%
      mutate(Identity = trimws(Identity))
    
    # Normalize with internal standards
    
    cali.peak <-
      cali %>%
      filter(substr(Identity, 1, 2) != "IS") %>%
      column_to_rownames("Identity")
    
    if (input$norm.is_new){
      cali.is <-
        cali %>%
        filter(substr(Identity, 1, 2) == "IS") %>%
        column_to_rownames("Identity")
      
      x.norm <-
        normalize_with_is(
          cali.peak,
          cali.is
        )  
      
    } else {
      
      x.norm <-
        cali.peak %>%
        rownames_to_column("Identity") %>%
        mutate(Normalizer = "None") %>%
        relocate(Normalizer, .after = "Identity")
      
    } 

    model.sel <- 
      vals$calibration$result.choose.modi$normalizer %>%
      filter(Identity %in% unique(x.norm$Identity))
    
    norm.sel <-
      data.table::rbindlist(
        apply( model.sel, 
               1,
               function(x){
                 x.norm %>% filter(Identity == x["Identity"] & Normalizer == x["Normalizer"])
               })
      )
    
    norm.sel.all <-
      x.norm %>%
        select(Identity) %>%
        unique() %>%
        left_join(norm.sel, by = "Identity")
    
    peak <-
      compute_concentrations( raw.file = norm.sel.all,
                              mod = vals$calibration$result.choose.modi$mods)
    # peak <-
    #   compute_concentrations( raw.file = input$peak_calib_input$datapath,
    #                           mod = vals$calibration$mod)
    # 
    vals$calibration$peak <- peak
    
    if (ncol(peak) > 20){
      vals$calibration$peak.short <- peak[, c(1:20)]
    } else {
      vals$calibration$peak.short <- peak[, c(1:ncol(peak))]
    }
    
  })
})

output$download_peak_concentrations <- downloadHandler(
  filename = function() {
    paste("Peak_concentrations", "xlsx", sep = ".")
  },
  
  content = function(file) {
    
    wb <- createWorkbook()
    
    addWorksheet(wb, "Peak_concentrations")
    writeData(wb, "Peak_concentrations", vals$calibration$peak)
    
    saveWorkbook(wb, file) 
    
  }
  
)

### Functions for calculation and save status during modification of data
make.model <-
  function(){
    data.met <- vals$calibration$keep
    k.i <- vals$calibration$k.i
    #k.i.new <- length(unique(data.met$Concentration))
    
    met <- NULL
    repeatn <- 1
    while( is.null(met) && repeatn <= 50 && k.i > 0) {
      print(repeatn)
      print(k.i)
      repeatn <- repeatn + 1
      try(
        met <- mgcv::gam( Intensity ~ s(Concentration, k = k.i), 
                          data = data.met, method = "REML")
      )
      k.i <- k.i - 1
    }
    
    vals$calibration$k.i <- length(met$coefficients)
    updateNumericInput(session, "smooth_k", value = vals$calibration$k.i)
    
    vals$calibration$model <- met
    summary <- summary(met)
    vals$calibration$deviance <- summary$dev.expl
    
    # tryCatch({
    # 
    #   if (!is.na(k.i) & k.i <= k.i.new){
    #     
    #     met <- mgcv::gam( Intensity ~ s(Concentration, k = k.i), 
    #                       data = data.met, method = "REML")
    #     
    #   } else {
    #     
    #     met <- mgcv::gam( Intensity ~ s(Concentration, k = k.i.new), 
    #                       data = data.met, method = "REML")
    #     
    #     vals$calibration$k.i <- k.i.new
    #     updateNumericInput(session, "smooth_k", value = vals$calibration$k.i)
    #     
    #   }
    #   
    #   vals$calibration$model <- met
    #   summary <- summary(met)
    #   vals$calibration$deviance <- summary$dev.expl
    # 
    # },
    # warning = function(warn){
    #   showNotification(paste0(warn), type = 'warning')
    # },
    # error = function(err){
    #   showNotification(paste0(err), type = 'err')
    # })
    
  }

update.temp <-
  function(){
    
    # Keep status in temporary
    vals$calibration$temp$keep[[input$check_calib_curve]][[input$choose_is]] <- 
      vals$calibration$keep
    
    vals$calibration$temp$exclude[[input$check_calib_curve]][[input$choose_is]] <-        
      vals$calibration$exclude  
    
    vals$calibration$temp$k.i[input$check_calib_curve, input$choose_is] <-
      vals$calibration$k.i
    
    vals$calibration$temp$model[[input$check_calib_curve]][[input$choose_is]] <-
      vals$calibration$model
    
    vals$calibration$temp$deviance[input$check_calib_curve, input$choose_is] <-
      vals$calibration$deviance 
    
    vals$calibration$temp$selection[input$check_calib_curve, input$choose_is] <-
      vals$calibration$selection
    
  }

### Plots
curve.plot <- reactive({
  list( input$check_calib_curve,
        input$choose_is)
})
  
observeEvent(curve.plot(), {
  
  if (!is.null(vals$calibration$result$data)){
    
    vals$calibration$keep.ini <-
      vals$calibration$temp$keep.ini[[input$check_calib_curve]][[input$choose_is]] 

    vals$calibration$keep <-
      vals$calibration$temp$keep[[input$check_calib_curve]][[input$choose_is]] 
    
    vals$calibration$exclude.ini <- 
      vals$calibration$temp$exclude.ini[[input$check_calib_curve]][[input$choose_is]] 
    
    vals$calibration$exclude <- 
      vals$calibration$temp$exclude[[input$check_calib_curve]][[input$choose_is]]       

    vals$calibration$k.i.ini <- 
      vals$calibration$temp$k[input$check_calib_curve, input$choose_is]  
    
    vals$calibration$k.i <- 
      vals$calibration$temp$k.i[input$check_calib_curve, input$choose_is]      

    vals$calibration$model.ini <-
      vals$calibration$temp$mods[[input$check_calib_curve]][[input$choose_is]]
    
    vals$calibration$model <-
      vals$calibration$temp$model[[input$check_calib_curve]][[input$choose_is]]

    vals$calibration$deviance.ini <-
      vals$calibration$temp$devis[input$check_calib_curve, input$choose_is]
    
    vals$calibration$deviance <-
      vals$calibration$temp$deviance[input$check_calib_curve, input$choose_is]

    vals$calibration$selection.ini <-
      vals$calibration$temp$selection.ini[input$check_calib_curve, input$choose_is]
    
    vals$calibration$selection <-
      vals$calibration$temp$selection[input$check_calib_curve, input$choose_is]
    
    vals$calibration$p2 <- c()
    
    updateNumericInput(session, "smooth_k", value = vals$calibration$k.i)
  }
})

smooth_k <- reactive({
  list( input$smooth_k )
})

observeEvent(smooth_k(), {
  
  vals$calibration$k.i <- input$smooth_k
  
  # Keep status in temporary
  if (!is.null(vals$calibration$temp$k.i)){
    make.model()
    update.temp()
  }

})

p1 <- reactive({
  
  
  event_data("plotly_click", source = "A")
  
})

observeEvent(p1(),{
  
  vals$calibration$p2 <- c(vals$calibration$p2, as.list(p1())$pointNumber)
  
})

output$selection <- renderPrint({ if (length(vals$calibration$p2+1) < 1) 
                                    { "Select data points to delete" }
                                  else 
                                    { vals$calibration$keep$Sample[vals$calibration$p2+1] } 
                               })

observeEvent(input$delete,{
  # browser()
  vals$calibration$keep <- 
    vals$calibration$keep %>%
      mutate(delete = ifelse(row_number() %in% c(vals$calibration$p2+1),TRUE,delete)) %>%
      filter(!delete)

  vals$calibration$exclude <- 
    anti_join(vals$calibration$keep.ini, vals$calibration$keep)
  
  make.model()
  update.temp()
  
  # And clear input?
  vals$calibration$p2 <- c()
  
})

observeEvent(input$clear,{
  
  vals$calibration$p2 <- c()
  
})

observeEvent(input$reset,{
  
  vals$calibration$keep <- vals$calibration$keep.ini
  vals$calibration$exclude <- vals$calibration$exclude.ini
  vals$calibration$k.i <- vals$calibration$k.i.ini
  vals$calibration$model <- vals$calibration$model.ini
  vals$calibration$deviance <- vals$calibration$deviance.ini
  vals$calibration$selection <- vals$calibration$selection.ini

  # Reset status in temporary
  update.temp()
  
  updateNumericInput(session, "smooth_k", value = NA)
  
})

observeEvent(input$force_select,{
  
  vals$calibration$selection <- TRUE
  
  vals$calibration$temp$selection[input$check_calib_curve, ] <- FALSE
  
  vals$calibration$temp$selection[input$check_calib_curve, input$choose_is] <-
    vals$calibration$selection
  
})

observeEvent(input$save_cali,{
  withBusyIndicatorServer("save_cali",{
    
    
    vals$calibration$result.modi$data <- 
      vals$calibration$temp$keep
    
    vals$calibration$result.modi$exclude <-        
      vals$calibration$temp$exclude  
    
    vals$calibration$result.modi$k <-
      vals$calibration$temp$k.i
    
    vals$calibration$result.modi$mods <-
      vals$calibration$temp$model
    
    vals$calibration$result.modi$devis <-
      vals$calibration$temp$deviance    

    vals$calibration$result.modi$selection <-
      vals$calibration$temp$selection 
    
    result.choose.modi <-
      choose_normalizer_from_calibration( mods = vals$calibration$result.modi$mods,
                                          devis = vals$calibration$result.modi$devis,
                                          k = vals$calibration$result.modi$k,
                                          selection = vals$calibration$result.modi$selection)
    
    
    vals$calibration$result.choose.modi <- result.choose.modi 
  })
})

output$calib_curve_plotly <- renderPlotly({
  
  #req(vals$calibration$result$data)

  if (!is.null(vals$calibration$result$data)){
    
    
    data.met <- vals$calibration$keep
    data.met.exclude <- vals$calibration$exclude
    k.i <- vals$calibration$k.i
    met <- vals$calibration$model
  
    pdf(file = NULL) # Mute display of plot
    pd <- plot(met)[[1]]
    dev.off()
    
    data.plot <- 
      data.frame( x =   pd$x,
                  fit = pd$fit,
                  se =  pd$se) %>%
      mutate( fit = fit + met$coefficients[["(Intercept)"]],
              ymin = fit - se,
              ymax = fit + se)

    
    ggplotly(
      ggplot(data = data.met, aes(x = x, y = fit)) +
        geom_point(size = 2.5, alpha = 0.5, aes(text = Sample), 
                   shape = 21, color = colorspace::darken("#0072B2", 0.3), fill = "#0072B2") +        
        geom_line(data = data.plot, aes(x = x, y = fit), color = "#999999", size = 1, alpha = 0.9) + 
        #geom_ribbon(aes(ymin = ymin, ymax = ymax), alpha = 0.1) + 
        geom_point(data = data.met.exclude, aes(x = Concentration, y = Intensity), alpha = 0.3, 
                   shape = 21, fill = NA, color = "black", size = 2.5) +
        labs(x = paste0("Concentration (", input$cont_unit, ")"),
             y = "Intensity") +
        theme_bw(),
      
      type = "scatter",
      mode = "markers",
      source = "A" 
    )
    
    
  }
})

### Table
output$deviance_table <- renderDataTable({

  if (!is.null(vals$calibration$result$data)){
    
    deviance <-
      vals$calibration$temp$deviance[input$check_calib_curve, , drop = FALSE]
    
    if (input$norm.is){
      
      selection <-
        vals$calibration$temp$selection[input$check_calib_curve, , drop = FALSE]
      
      selection[selection == TRUE] <- "Selected"
      selection[selection == FALSE] <- ""
      
      deviance <- rbind(deviance, selection)
      
      deviance.tbl <- 
        deviance %>%
        data.table::transpose(keep.names = "IS") %>%
        rename(Deviance = V1,
               Selection = V2) %>%
        arrange(desc(Deviance))
        #mutate(Deviance = scales::scientific(Deviance, digits = 3))
      
    } else {
      deviance.tbl <- 
        deviance%>%
        rename(Deviance = None)
        #mutate(Deviance = scales::scientific(Deviance, digits = 3))
    }
    
    
    datatable(deviance.tbl) %>%
      formatRound(columns=c('Deviance'), digits=3)
  }
  
})

output$peak_concentrations_table <- renderDataTable({

  result.short <- vals$calibration$peak.short
  datatable(result.short)

})