##### Functions

library(tidyverse)
library(ropls)

##### OPLSDA

# Color samples
observeEvent(input$dr_oplsda_by_btn,{
  withBusyIndicatorServer("dr_oplsda_by_btn", {
    vals$model_by <- input$dr_oplsda_by
  })
}) 

observeEvent(input$dr_color_sample_by,{
  withBusyIndicatorServer("dr_color_sample_by", {
    vals$color_group <- input$dr_color_sample_by
  })
})  

observeEvent(input$dr_highlight_sample,{
  withBusyIndicatorServer("dr_highlight_sample", {
    
    hlight.sample <- input$dr_highlight_sample
    data.loaded <- vals$datalist$loaded
    
    new.group <- rownames(data.loaded)
    new.group[new.group %in% hlight.sample] <- "Highlighted"
    new.group[!new.group =="Highlighted"] <- "Others"
    
    vals$datalist$sample.info[, "Highlight"] <- new.group
    vals$color_group <- "Highlight" 
    
  })
  
})

### Plots

output$dr_oplsda_top_plot <- renderPlotly({
  covariate <- vals$color_group
  color_by <- as.factor(vals$datalist$sample.info[,covariate])
  model_by <- vals$model_by
  
  data.loaded <- vals$datalist$loaded
  sample.info <- vals$datalist$sample.info
  
  Sample <- rownames(data.loaded)
  factor <- as.factor(sample.info[, model_by])
  
  # oplsda <- opls(data.loaded, factor,
  #                predI = 2, orthoI = 2,
  #                subset = "odd")
  oplsda <- opls(data.loaded, factor,
                 predI = 2, orthoI = 2, permI = 20)
  
  score <- data.frame(o1=oplsda@scoreMN[,1], o2=oplsda@orthoScoreMN[,1])
  #trainVi <- getSubsetVi(oplsda)
  
  p <-
    ggplot(score, aes(x = o1, y = o2, text = Sample)) +
      geom_point(aes(color = color_by), alpha =  0.7) +
      theme(legend.title = element_blank())
      
  return(p)
})

### Table
output$filter_summary_table <- renderTable({
    data.loaded = vals$datalist$loaded

    dat <- list()
    dat['Number of Samples'] <- nrow(data.loaded)
    dat['Number of Features'] <- ncol(data.loaded)
    
    df <- as.data.frame(unlist(dat))

    # Formatting
    df$temp <- rownames(df)
    colnames(df) <- c("", "Summary")
    df <- df[,c(2,1)]
    df[,2] <- as.character(round(df[,2]))
    return(df)
})
