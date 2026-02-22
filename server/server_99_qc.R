#####--------------------------- QC internal standard -------------------- #####

# Extract theoretical internal standard info
#dir_IS <- isolate(pathlist$path_QC_IS_peaklist)
figure_height = 900

# Define functions
Check_New_File = function(){  #  cheap function whose values over time will be tested for equality;
  #  inequality indicates that the underlying value has changed and needs to be 
  #  invalidated and re-read using valueFunc
  
  filenames <- list.files(pathlist$path_QC_IS_peaklist, pattern="*.csv", full.names=TRUE)
  length(filenames)
}

Read_All_Data = function(){ # A function that calculates the underlying value
  
  filenames <- sort(list.files(pathlist$path_QC_IS_peaklist, pattern="*.csv", full.names=TRUE))
  
  all_file <- data.frame()
  for (i in 1: length(filenames)) {
    new_file <- read.csv(filenames[i], sep=";", stringsAsFactors=FALSE )
    
    new_file <- new_file %>%
      rename(Intensity = 8,
             m.z = row.m.z,
             RT = row.retention.time,
             ISTD = row.identity..main.ID.
      ) %>%
      mutate(
        colname = colnames(new_file)[8],
        order_ind = gregexpr(".mzML.Peak.area", colname)[[1]],
        Order.sample = strsplit(colname, "_")[[1]][4],
        #Order.sample = as.numeric(substr(colname, order_ind-10, order_ind-8)),
        Sample = substr(colname, 1, order_ind-1)
      )
    
    all_file <- rbind(all_file, new_file)
  }
  
  # Add new order
  all_orders <- sort(unique(all_file$Order.sample))
  all_file <- all_file %>%
    mutate( Order = match(Order.sample, all_orders))
  
  ISTD.file <- 
    isolate(vals$setups$istd)

  # Combine with theoretical ISTD
  combined_file <- left_join(all_file, ISTD.file, by = c("ISTD" = "Name") )
  combined_file <- combined_file %>%
    group_by(ISTD) %>%
    mutate(
      median.RT        = median(RT,  na.rm = TRUE),
      median.m.z       = median(m.z, na.rm = TRUE),
      median.intensity = median(Intensity, na.rm = TRUE),
      RSD.intensity    = sd(Intensity, na.rm = TRUE)/mean(Intensity, na.rm = TRUE)*100) %>%
    ungroup()
  
  if (input$ref_type == "reference") {
    
    combined_file <- combined_file %>%
      mutate(
        RT.dev = RT - Theoretical.RT,
        m.z.dev = (m.z - Theoretical.m.z)/Theoretical.m.z*1E6,
        Intensity.dev = (Intensity - median.intensity)/median.intensity*100)
    
  } else if (input$ref_type == "median") {
    
    combined_file <- combined_file %>%
      mutate(
        RT.dev = RT - median.RT,
        m.z.dev = (m.z - median.m.z)/median.m.z*1E6,
        Intensity.dev = (Intensity - median.intensity)/median.intensity*100) 
  }
  
  return(combined_file)
}

integer_breaks <- function(n = 5, ...) {
  fxn <- function(x) {
    breaks <- floor(pretty(x, n, ...))
    names(breaks) <- attr(breaks, "labels")
    breaks
  }
  return(fxn)
}


### Plots

sampled_data <- reactivePoll(10, session, Check_New_File, Read_All_Data)    
# 10: number of milliseconds to wait between calls to checkFunc

output$plot1 <- plotly::renderPlotly({

  sampled_data = sampled_data()
  sample_nr <- max(sampled_data$Order)
  figure_width <- sample_nr*40 

  if (figure_width < 600) {
    figure_width <- 600
  }
  
  #sampled_data <- combined_file
  p1 <- ggplotly(ggplot(sampled_data, aes(Order, RT, color = ISTD, text = Sample)) +
                   #geom_text(aes(label = ISTD.ID), hjust=0.5, vjust=0.5) +
                   geom_point(aes(shape = ISTD)) + scale_shape_manual(values = c(1:25)) +
                   theme_bw() +
                   labs( #title = "Change of Retention Time over Running Time",
                         x = "",
                         y = "RT (min)",
                         color = "Internal standard", shape ="") +
                   scale_x_continuous(limits = c(0, sample_nr), breaks = integer_breaks(sample_nr))
                 
                 , width = figure_width, height = figure_height
  )
  
  p2 <- ggplotly(ggplot(sampled_data, aes(Order, RT.dev, color = ISTD, text = Sample)) +
                   #geom_text(aes(label = ISTD.ID), hjust=0.5, vjust=0.5) +
                   geom_point(aes(shape = ISTD)) + scale_shape_manual(values = c(1:25)) +
                   theme_bw() +
                   labs( #title = "Change of RT Deviation over Running Time",
                         x = "Running order",
                         y = "Deviation: RT (min)",
                         color = "", shape ="") +
                   scale_x_continuous(limits = c(0, sample_nr), breaks = integer_breaks(sample_nr))
                 
                 , width = figure_width, height = figure_height
  )
  p2 <- style(p2, showlegend = FALSE)
  
  subplot(p1, p2, nrows = 2, margin = 0.04, titleX = TRUE, titleY = TRUE) %>%
    layout(annotations = list(
      list(x = 0,  
           y = 1.0,  
           text = "Change of Retention Time over Running Time",  
           xref = "paper",  
           yref = "paper",  
           xanchor = "left",  
           yanchor = "bottom",  
           showarrow = FALSE),
      list(x = 0,  
           y = 0.46,  
           text = "Change of RT Deviation over Running Time",  
           xref = "paper",  
           yref = "paper",  
           xanchor = "left",  
           yanchor = "bottom",  
           showarrow = FALSE)
    ))
  
})


output$plot2 <- plotly::renderPlotly({
  
  sampled_data = sampled_data()
  sample_nr <- max(sampled_data$Order)
  figure_width <- sample_nr*40 

  if (figure_width < 600) {
    figure_width <- 600
  }
  
  p1 <- ggplotly(ggplot(sampled_data, aes(Order, m.z, color = ISTD, text = Sample)) +
                   #geom_text(aes(label = ISTD.ID), hjust=0.5, vjust=0.5) +
                   geom_point(aes(shape = ISTD)) + scale_shape_manual(values = c(1:25)) +
                   theme_bw() +
                   labs( #title = "Change of m/z over Running Time",
                         x = "",
                         y = "m/z",
                         color = "Internal standard", shape ="") +
                   scale_x_continuous(limits = c(0, sample_nr), breaks = integer_breaks(sample_nr))
                 
                 , width = figure_width, height = figure_height
  )
  
  p2 <- ggplotly(ggplot(sampled_data, aes(Order, m.z.dev, color = ISTD, text = Sample)) +
                   #geom_text(aes(label = ISTD.ID), hjust=0.5, vjust=0.5) +
                   geom_point(aes(shape = ISTD)) + scale_shape_manual(values = c(1:25)) +
                   theme_bw() +
                   labs( #title = "Change of m/z Deviation over Running Time",
                         x = "Running order",
                         y = "Deviation: m/z (ppm)",
                         color = "", shape ="") +
                   scale_x_continuous(limits = c(0, sample_nr), breaks = integer_breaks(sample_nr))
                 
                 , width = figure_width, height = figure_height
  )
  p2 <- style(p2, showlegend = FALSE)
  
  subplot(p1, p2, nrows = 2, margin = 0.04, titleX = TRUE, titleY = TRUE) %>%
    layout(annotations = list(
      list(x = 0,  
           y = 1.0,  
           text = "Change of Retention Time over Running Time",  
           xref = "paper",  
           yref = "paper",  
           xanchor = "left",  
           yanchor = "bottom",  
           showarrow = FALSE),
      list(x = 0,  
           y = 0.46,  
           text = "Change of RT Deviation over Running Time",  
           xref = "paper",  
           yref = "paper",  
           xanchor = "left",  
           yanchor = "bottom",  
           showarrow = FALSE)
    ))
})

output$plot3 <- plotly::renderPlotly({
  
  sampled_data = sampled_data()
  sample_nr <- max(sampled_data$Order)
  figure_width <- sample_nr*40 
  
  if (figure_width < 600) {
    figure_width <- 600
  }
  
  p1 <- ggplotly(ggplot(sampled_data, aes(Order, Intensity, color = ISTD, text = Sample)) +
                   #geom_text(aes(label = ISTD.ID), hjust=0.5, vjust=0.5) +
                   geom_point(aes(shape = ISTD)) + scale_shape_manual(values = c(1:25)) +
                   theme_bw() +
                   labs( #title = "Change of Peak Area over Running Time",
                         x = "",
                         y = "Peak area",
                         color = "Internal standard", shape ="") +
                   scale_x_continuous(limits = c(0, sample_nr), breaks = integer_breaks(sample_nr))
                 
                 , width = figure_width, height = figure_height
  )
  
  p2 <- ggplotly(ggplot(sampled_data, aes(Order, Intensity.dev, color = ISTD, text = Sample)) +
                   #geom_text(aes(label = ISTD.ID), hjust=0.5, vjust=0.5) +
                   geom_point(aes(shape = ISTD)) + scale_shape_manual(values = c(1:25)) +
                   theme_bw() +
                   labs( #title = "Change of Peak Area Deviation over Running Time",
                         x = "Running order",
                         y = "Deviation: Peak area (%)",
                         color = "", shape ="") +
                   scale_x_continuous(limits = c(0, sample_nr), breaks = integer_breaks(sample_nr))
                 
                 , width = figure_width, height = figure_height
  )  
  p2 <- style(p2, showlegend = FALSE)
  
  subplot(p1, p2, nrows = 2, margin = 0.04, titleX = TRUE, titleY = TRUE) %>%
    layout(annotations = list(
      list(x = 0,  
           y = 1.0,  
           text = "Change of Retention Time over Running Time",  
           xref = "paper",  
           yref = "paper",  
           xanchor = "left",  
           yanchor = "bottom",  
           showarrow = FALSE),
      list(x = 0,  
           y = 0.46,  
           text = "Change of RT Deviation over Running Time",  
           xref = "paper",  
           yref = "paper",  
           xanchor = "left",  
           yanchor = "bottom",  
           showarrow = FALSE)
    )) 
})    

output$plot4 <- renderPlotly({
  
  sampled_data = sampled_data()
  summary <- sampled_data %>%
    select( ISTD, RSD.intensity) %>%
    unique()
  summary$ISTD <- factor(summary$ISTD, levels = summary$ISTD[order(summary$ISTD, decreasing = TRUE)])
  
  p1 <- ggplotly(ggplot(summary, aes(ISTD, RSD.intensity)) +
          #geom_text(aes(label = ISTD.ID), hjust=0.5, vjust=0.5) +
          geom_bar(stat = "Identity") +
          theme_bw() +
          labs( #title = "RSD of internal standards",
                x = "Internal standards",
                y = "RSD (%)") +
          coord_flip()
        
        , width = 1200
  )
  
  p1 %>%
    layout(annotations = list(
      list(x = 0,  
           y = 1.0,  
           text = "RSD of internal standards",  
           xref = "paper",  
           yref = "paper",  
           xanchor = "left",  
           yanchor = "bottom",  
           showarrow = FALSE)
    ))
})

### Table
output$IS_summary_table <- renderDataTable({
  
  sampled_data = sampled_data()
  summary <- sampled_data %>%
    select(ISTD, Theoretical.RT, median.RT, Theoretical.m.z, median.m.z, median.intensity, RSD.intensity) %>%
    unique()  
  
  datatable( summary, caption = "Summary") %>%
    formatRound(c(2:7), 3)
})  

### Linearity
output$IS_RT_linearity <- renderPlotly({
  
  sampled_data = sampled_data()
  summary <- sampled_data %>%
    select(ISTD, Theoretical.RT, median.RT, Theoretical.m.z, median.m.z, median.intensity, RSD.intensity) %>%
    unique()  
  
  p1 <- ggplotly(ggplot(summary, aes(x = Theoretical.RT, y = median.RT, color = ISTD )) +
          geom_abline(intercept = 0, slope = 1, color = "gray") +
          geom_smooth(method = "lm", se = FALSE, linetype = "dashed", color = "blue", alpha = 0.1) +
          geom_point(size = 2, aes(shape = ISTD)) + scale_shape_manual(values = c(1:25))
          
          ,width = 1200
        ) 

  p1 %>%
    layout(annotations = list(
      list(x = 0,  
           y = 1.0,  
           text = "Retention time linearity of internal standards",  
           xref = "paper",  
           yref = "paper",  
           xanchor = "left",  
           yanchor = "bottom",  
           showarrow = FALSE)
    ))
  
})



#####--------------------------- Download QC report ---------------------- #####

output$download_qc_report <- downloadHandler(
  filename = function() {
    paste('QC_internal_standard_report', sep = '.', switch(
      input$format, PDF = 'pdf', HTML = 'html', Word = 'docx'
    ))
  },
  
  content = function(file) {
    src <- normalizePath("utils/functions/qc/QC_IS_report.Rmd")
    
    #Temporarily switch to the temp dir, in case do not have write
    #permission to the current working directory
    
    owd <- setwd(tempdir())
    on.exit(setwd(owd))
    file.copy(src, 'report.Rmd', overwrite = TRUE)
    
    sampled_data = sampled_data()
    out <- rmarkdown::render('report.Rmd', switch(
      input$format,
      PDF = pdf_document(), HTML = html_document(), Word = word_document()
    ))
    file.rename(out, file)
  }
)
