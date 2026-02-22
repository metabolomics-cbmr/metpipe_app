
#####--------------------------- Calculate RT mapping -------------------- #####

output$download_rt_mapping_example <- downloadHandler(
  filename = function() {
    paste("rt_mapping_example", "xlsx", sep = ".")
  },
  
  content = function(file) {
    file.copy("example_data/Example_03_00_RT_mapping.xlsx", file)
  }
  
)

observeEvent(input$calc_rt_pairs, {
  withBusyIndicatorServer("calc_rt_pairs",{
    
  # Import
  ref.file <- input$rt_mapping_input$datapath
  curve_type <- input$rt_mapping_method
  #cor_threshold <- input$corr_thres
  #mz_tolerance <- input$mz_tolerance_rtm
  
  sheets <- length(openxlsx::getSheetNames(ref.file))
  
  # Compute RT pairs
  # if ((method == "Method_1" & sheets == 2) |
  #     (method == "Method_2" & sheets == 3) ){
    
    ref <- 
      rt_mapping( ref.file)
    
  #}
  
  ref <-
    ref %>%
    mutate(delete = FALSE,
           pair = row_number())

  vals$rt_mapping$ref <- ref
  vals$rt_mapping$curve_type <- curve_type
  # Create temporary list for modification
  vals$rt_mapping$keep <- ref # All changes happen here
  
  exclude <- ref
  exclude <- exclude[0, ]
  vals$rt_mapping$exclude <- exclude
  
  })
})

observeEvent(input$calc_rt_mapping, {
  withBusyIndicatorServer("calc_rt_mapping",{
    
    # Import
    ref.file <- input$rt_mapping_input$datapath
    
    ref <- 
      vals$rt_mapping$keep
    
    result <-
      rt_mapping_predict( ref.file,
                          ref,
                          curve_type = vals$rt_mapping$curve_type)
    
    vals$rt_mapping$result <- result
    
  })
})

output$download_rt_mapping <- downloadHandler(
  filename = function() {
    paste("RT_prediction", "xlsx", sep = ".")
  },
  
  content = function(file) {
    
    wb <- createWorkbook()
    
    addWorksheet(wb, "RT_prediction")
    writeData(wb, "RT_prediction", vals$rt_mapping$result)
    
    ref <-
      vals$rt_mapping$keep %>%
      select(-c("delete", "pair"))
    
    addWorksheet(wb, "RT_reference")
    writeData(wb, "RT_reference", ref)
    
    saveWorkbook(wb, file) 
    
  }
  
)

p1 <- reactive({
  
  event_data("plotly_click", source = "A")
  
})

p2 <- reactiveValues(points = c())

observeEvent(p1(),{
  
  p2$points <- c(p2$points,as.list(p1())$pointNumber)
  
})

observeEvent(input$delete_rtm,{
  # browser()
  vals$rt_mapping$keep <- 
    vals$rt_mapping$keep %>%
      mutate(delete = ifelse(row_number() %in% c(p2$points+1), TRUE, delete)) %>%
      filter(!delete)
  
  vals$rt_mapping$exclude <- 
    anti_join(vals$rt_mapping$ref, vals$rt_mapping$keep)
  
  # clear input
  p2$points <- c()
  
})

observeEvent(input$clear_rtm,{
  
  p2$points <- c()
  
})

observeEvent(input$reset_rtm,{
  
  vals$rt_mapping$keep <- vals$rt_mapping$ref
  exclude <- vals$rt_mapping$ref
  exclude <- exclude[0, ]
  vals$rt_mapping$exclude <- exclude
  p2$points <- c()
  
})

output$selection_rtm <- 
  renderPrint({ if (length(p2$points+1) < 1){
                  "Select data points to delete"
                } else {
                  vals$rt_mapping$keep$pair[p2$points+1]
                } 
  })

# observeEvent(input$save_rt,{
#   withBusyIndicatorServer("save_rt",{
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
    
    data.rt.exclude <- 
      vals$rt_mapping$exclude

    ### Fit piecewise polynomials
    fit <- pracma::ppfit(data.rt$RT.old, 
                         data.rt$RT.new, 
                         xi = data.rt$RT.old,
                         method = vals$rt_mapping$curve_type)
    
    xs <- pracma::linspace(min(data.rt$RT.old), max(data.rt$RT.old), 100)
    yfit <- pracma::ppval(fit, xs)
    
    data.fit <- data.frame(xs = xs, yfit = yfit)
    
    ggplotly(
      ggplot(data = data.rt, aes(x = RT.old, y = RT.new)) +
        geom_point(size = 2.5, alpha = 0.5, aes(text = pair), 
                   shape = 21, color = colorspace::darken("#0072B2", 0.3), fill = "#0072B2") +        
        geom_line(data = data.fit, aes(x = xs, y = yfit), color = "#999999", size = 1, alpha = 0.9) + 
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

  result <- vals$rt_mapping$result
  datatable(result)

})