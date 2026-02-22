#####--------------------------- Setup ----------------------------------- #####
# Reactive values for data files
vals <- reactiveValues(
  calibration = list()
)

source("utils/functions/calibration/plot_gam.R")

#####--------------------------- Generate sample lsit -------------------- #####

output$download_sample_list_template <- downloadHandler(
  filename = function() {
    paste("download_calibration_example", "xlsx", sep = ".")
  },
  
  content = function(file) {
    file.copy("utils/test_file/Calibration_lip1_pos_IS_dilution_02032022.xlsx", file)
  }
  
)

observeEvent(input$calc_calib_curve, {
  withBusyIndicatorServer("calc_calib_curve",{
    
  source("utils/functions/calibration/compute_calib_curve.R")
  
  # Import
  file <- input$calibration_input$datapath
  
  cali <-
    read.xlsx( file, sheet = 1)
  
  cont <-
    read.xlsx( file, sheet = 2)
  
  # Normalize with internal standards
  source("utils/functions/calibration/normalize_with_is.R")
  
  cali.peak <-
    cali %>%
    filter(substr(Identity, 1, 2) != "IS") %>%
    column_to_rownames("Identity")
  
  if (input$norm.is){
    cali.is <-
      cali %>%
      filter(substr(Identity, 1, 2) == "IS") %>%
      column_to_rownames("Identity")
    
    x.norm <-
      normalize_with_is(
        cali.peak,
        cali.is,
        verbose = FALSE
      )  
    
    is.name <- rownames(cali.is)
    updateSelectInput(session, "choose_is", choices = is.name)
    
  } else {
    
    x.norm <-
      cali.peak %>%
      rownames_to_column("Identity") %>%
      mutate(Normalizer = "None") %>%
      relocate(Normalizer, .after = "Identity")
    
  } 
  # Compute calibration curve
  result <- 
    compute_calib_curve( raw.file = x.norm,
                         concentration.file = cont,
                         dilution.nr = input$dilution_nr,
                         k = NULL, # If specify k, it should be a vector and each element indicates the smoothness of each curve. e.g. c(5,5,6)
                         choose.normalizer = FALSE
    )
  
  # result.choose <-
  #   choose_normalizer_from_calibration( mods = result$mods,
  #                                       devis = result$devis,
  #                                       k = result$k) 

  vals$calibration$result <- result
  
  calib.name <- names(result$mod)
  updateSelectInput(session, "check_calib_curve", choices = calib.name)
  
  })
})

observeEvent(input$calc_concentrations, {
  withBusyIndicatorServer("calc_concentrations",{
    
    source("utils/functions/calibration/compute_concentrations.R")
    
    peak <-
      compute_concentrations( raw.file = input$peak_calib_input$datapath,
                              mod = vals$calibration$mod)
    
    vals$calibration$peak <- peak
    
    if (ncol(peak) > 20){ 
      vals$calibration$peak.short <- peak[, c(1:4, 8:20)]
    } else {
      vals$calibration$peak.short <- peak[, c(1:4, 8:ncol(peak))]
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

### Plots
observeEvent(input$check_calib_curve, {
  
  if (!is.null(vals$calibration$result$data)){
    data.met <-
      vals$calibration$result$data %>%
      filter(Identity == input$check_calib_curve & Normalizer == input$choose_is) %>%
      mutate(x = Concentration,
             fit = Intensity)
    
    vals$calibration$data.met <- data.met
    vals$calibration$keeprows <- rep(TRUE, nrow(data.met))
  }
})

# output$calib_curve_plotly <- renderPlotly({
#   
#   p <- vals$calibration$p
#   
#   return(p)
#   
# })

output$calib_curve_plot <- renderPlot({

  keep    <- vals$calibration$data.met[ vals$calibration$keeprows, , drop = FALSE]
  exclude <- vals$calibration$data.met[ !vals$calibration$keeprows, , drop = FALSE]

  # data.met <-
  #   vals$calibration$result$data %>%
  #   filter(Identity == input$check_calib_curve & Normalizer == input$choose_is) %>%
  #   mutate(x = Concentration,
  #          y = Intensity)

  if (!is.na(input$smooth_k)){
    
    k.i <- input$smooth_k 
    
  } else {
    
    k.i <- vals$calibration$result$k[input$check_calib_curve, input$choose_is]
    
  }

  met <- mgcv::gam( Intensity ~ s(Concentration, k = k.i), 
                    data = keep, method = "REML")

  p <- plot_gam(met,
                data = keep)  +
       geom_point(data = exclude, shape = 21, fill = NA, color = "black", alpha = 0.25)

  #vals$calibration$p <- p
  # p
  return(p)
  
})

# Toggle points that are clicked
observeEvent(input$plot1_click, {
  res <- nearPoints(vals$calibration$data.met, input$plot1_click, allRows = TRUE)
  
  vals$calibration$keeprows <- xor(vals$calibration$keeprows, res$selected_)
})

# Toggle points that are brushed, when button is clicked
observeEvent(input$exclude_toggle, {
  res <- brushedPoints(vals$calibration$data.met, input$plot1_brush, allRows = TRUE)
  
  vals$calibration$keeprows <- xor(vals$calibration$keeprows, res$selected_)
})

# Reset all points
observeEvent(input$exclude_reset, {
  
  data.met <-
    vals$calibration$result$data %>%
    filter(Identity == input$check_calib_curve & Normalizer == input$choose_is) %>%
    mutate(x = Concentration,
           fit = Intensity)
  
  vals$calibration$data.met <- data.met
  vals$calibration$keeprows <- rep(TRUE, nrow(data.met))
  
})
### Table
output$peak_concentrations_table <- renderDataTable({
  
  datatable(vals$calibration$peak.short)

})