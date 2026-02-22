##### Functions

update_inputs <- function(session) {
  updateCovariate(session)
  updateSample(session)
}

# Update samples
updateSample <- function(session){
  
  data.loaded  <- vals$datalist$data
  sample.name  <- rownames(data.loaded)
  feature.name <- colnames(data.loaded)
  
  data.istd  <- vals$datalist$data.istd
  istd.name <- colnames(data.istd)
  
  # Check istd
  updateSelectInput(session, "checkis_istd_dis",        choices = istd.name)  
  
  # Filter
  updateSelectInput(session, "filter_sample_dis",       choices = sample.name)
  updateSelectInput(session, "filter_feature_dis",      choices = feature.name)
  updateSelectInput(session, "filter_highlight_sample", choices = sample.name)
  
  #LM
  updateSelectInput(session, "lm_plot_met",             choices = feature.name)
  updateSelectInput(session, "lmm_plot_met",            choices = feature.name)
  updateSelectInput(session, "ancova_plot_met",         choices = feature.name)
  
}

# Update covariate
updateCovariate <- function(session){
  
  sample.info      <- vals$datalist$sample.info
  covariates       <- colnames(sample.info[, -c(1:3)])
  cov.default      <- "Sample.type"
  sample.type.name <- unique(sample.info$Sample.type)
  
  # Filter
  updateSelectInput(session, "filter_color_sample_by", choices = covariates, selected = cov.default)
  updateSelectInput(session, "filter_sample_type_dis", choices = sample.type.name)  
  updateSelectInput(session, "dr_oplsda_by",           choices = covariates)
  updateSelectInput(session, "dr_color_sample_by",     choices = covariates)
  
  # LM
  updateSelectInput(session, "lm_independent_vars",    choices = covariates)
  updateSelectInput(session, "lm_coef_show",           choices = NULL)
  updateSelectInput(session, "lmm_independent_vars",   choices = covariates)
  updateSelectInput(session, "lmm_random_vars",        choices = covariates)
  updateSelectInput(session, "lmm_coef_show",          choices = NULL)
  updateSelectInput(session, "anova_factor_vars",      choices = covariates)
  
  updateSelectInput(session, "ancova_factor_vars",     choices = covariates)
  updateSelectInput(session, "ancova_covariates",      choices = covariates)
  updateSelectInput(session, "ancova_coef_show",       choices = NULL)
  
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

observeEvent(input$upload_example,{
  withBusyIndicatorServer("upload_example", {
    if (input$example_data == "toy"){
      
      data.peaks.loaded <-
        readxl::read_excel( "example_data/Example_06_02_01_peaklist_IEM_no_standard_name.xlsx")

      peaks <-
        cbind(data.peaks.loaded[, c("mz", "rt", "Identity")], data.peaks.loaded[, 8:ncol(data.peaks.loaded)])

      data.design <-
        readxl::read_excel( "example_data/Example_06_02_02_sample_info_IEM_no_standard_name.xlsx")
      
      sample.info <-
        extract_sample_info( files = colnames(peaks)[4:length(colnames(peaks))],
                             path.meta = data.design,
                             meta.match.col = "Sample.name",
                             sample.pattern = NULL,
                             standard.name = FALSE,
                             qc.sample.type = qc.sample.type,
                             calibration.sample.type = calibration.sample.type)
      
      sample.info[, "Highlight"] <- rep("Others", nrow(sample.info))
      
      datalist <-
        prepare_datalist( peaks = peaks,
                          sample.info = sample.info,
                          sample.pattern = NULL,
                          type.to.remove = NULL )
        
    } 

    # Update vals
    vals$datalist <- datalist
    vals$datalist.pre <- vals$datalist
    vals$datalist$pre.method <- data.frame(step = "", method = "")

    # Update ui
    update_inputs(session)
    
  })
})

observeEvent(input$upload_DataFiles,{
  withBusyIndicatorServer("upload_DataFiles", {
    
  # input <- list()
  # input$peaks$datapath <- "example_data/Example_06_01_01_peaktable_targeted_pos.csv"
  # input$design$datapath <- "example_data/Example_06_01_02_AMP_meta.xlsx"
  # input$sep.datafiles <- ";"
  # input$sample.pattern <- ".mzML Peak area"
  # input$standard.name <- TRUE

  if (input$sample.pattern == "none") {
    sample.pattern <- NULL
  } else {
    sample.pattern <- input$sample.pattern
  }
  
  if(stringr::str_ends(input$peaks$datapath, "xlsx")) { 
    
    data.peaks.loaded <- 
      readxl::read_excel( input$peaks$datapath)

  } else {
    
    data.peaks.loaded <- 
      read.table( 
        file = input$peaks$datapath,
        header = TRUE, 
        sep = input$sep.datafiles, 
        stringsAsFactors = FALSE,
        check.names = FALSE)    
  }
  
    
  if (!is.null(input$design)) {
    
    if(stringr::str_ends(input$design$datapath, "xlsx")) { 
      
      data.design <- 
        readxl::read_excel( input$design$datapath ) %>%
        mutate(Sample.name = trimws(Sample.name))
      
    } else {
      
      data.design <-
        read.table( 
          file = input$design$datapath,
          header = TRUE, 
          sep = input$sep.datafiles,
          stringsAsFactors = FALSE,
          check.names = FALSE) %>%
        mutate(Sample.name = trimws(Sample.name))
      
    }
    
    meta.match.col <- "Sample.name"
    
  } else {
    
    data.design <- NULL
    meta.match.col <- NULL
  }
  
  peaks <-
    cbind(data.peaks.loaded[, c("mz", "rt", "Identity")], data.peaks.loaded[, 8:ncol(data.peaks.loaded)])

  sample.info <-
    extract_sample_info( files = colnames(peaks)[4:ncol(peaks)],
                         path.meta = data.design,
                         meta.match.col = meta.match.col,
                         sample.pattern = sample.pattern,
                         standard.name = input$standard.name,
                         qc.sample.type = qc.sample.type,
                         calibration.sample.type = calibration.sample.type)

  sample.info[, "Highlight"] <- rep("Others", nrow(sample.info))
  
  datalist <-
    prepare_datalist( peaks = peaks,
                      sample.info = sample.info,
                      sample.pattern = sample.pattern,
                      type.to.remove = NULL )
  
  print(names(datalist))
  
  # update vals
  vals$datalist <- datalist
  vals$datalist.pre <- vals$datalist  
  
  # Update ui
  update_inputs(session)
  })
})

