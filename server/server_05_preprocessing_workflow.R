
html.width <- 1200
html.height <- 3000

##### Example input
observeEvent(input$show_example, {
  withBusyIndicatorServer("show_example",{
    
    addResourcePath("html", "./example_data/processing_pipeline")

    vals$output$output_Preprocessing_IS <- "03_01_Preprocessing_IS_2023-03-09.html"
    vals$output$output_QC_IS <- "03_02_QC_IS_2023-03-09.html"
    vals$output$output_Preprocessing <- "03_03_Preprocessing_2023-03-09.html"
    vals$output$output_Clean_peaktable <- "04_Clean_peaktable_2023-03-09.html"
    vals$output$output_Normalization_comparison <- "05_Normalization_comparison_2023-03-09.html"
    vals$output$output_Merge_and_map_names <- "06_Merge_and_map_names_2023-03-09.html"
    vals$output$output_workflow <- "MS1_preprocessing_workflow_Test_LIP.html"
    
  })
})

output$workflow_markdown <- renderUI({
  
  if (!is.null(vals$output$output_workflow)){
    
    output <- paste0("html/", stringr::str_split_i(vals$output$output_workflow, "/", -1))
    tags$iframe(
      seamless="seamless",
      src=output, width=html.width, height=2000)
    
  }
  
})

##### Input
volumes = getVolumes()()
shinyDirChoose(
  input,
  'pip_path_mzml',
  roots = volumes, #c(home = "J:/CBMR/SUN-CBMR-Metabolomics"),
  filetypes = c('', 'txt', 'bigWig', "tsv", "csv", "bw")
)

pip_path_mzml <- reactive(input$pip_path_mzml)

output$pip_out_path_mzml <- renderText({
  pathlist$path_mzml
})

observeEvent(input$pip_path_mzml, {
  
  if (!"path" %in% names(pip_path_mzml())) return()
  home <- substr(pip_path_mzml()$root, gregexpr(":", pip_path_mzml()$root)[[1]][1] - 1, gregexpr(":", pip_path_mzml()$root)[[1]][1]) 
  pathlist$path_mzml <-
    file.path(home, paste(unlist(pip_path_mzml()$path[-1]), collapse = .Platform$file.sep))

})

observeEvent(input$input_btn, {
  withBusyIndicatorServer("input_btn",{
    
    vals$params$run.pipeline <- TRUE
    
    print(pathlist$path_mzml)
    vals$params$path.mzml <- paste0(gsub("\\\\", "/", pathlist$path_mzml), "/")
    print(vals$params$path.mzml)
    vals$params$standard.name <- input$standard.name  # TRUE, FALSE

    # Metadata
    if (input$path.meta == ""){
      vals$params$path.meta <- NULL
    } else {
      vals$params$path.meta <- input$path.meta 
    }
    
    vals$params$path.meta.pos <- vals$params$path.meta
    vals$params$path.meta.neg <- vals$params$path.meta
    
    if (vals$params$standard.name) { # "Sample" for standard.name = TRUE, "Sample.name" for standard.name = FALSE
      
      vals$params$meta.match.col <- "Sample" 
      
    } else {
      
      vals$params$meta.match.col <- "Sample.name" 
      
    }
    
    # Library match
    vals$params$rt_tolerance <- input$pip_rt_tolerance
    vals$params$mz_tolerance <- input$pip_mz_tolerance
    
    # Pool samples to use for evaluation
    vals$params$type.use.to.optimize <- input$type.use.to.optimize  # For optimizing XCMS parameters
    vals$params$po.sample.to.use <- input$po.sample.to.use      # For evaluate normalization
    
    ### Only modify if not standard workflow
    
    if (input$method == ""){
      
      vals$params$method <- strsplit(strsplit(vals$params$path.mzml, "mzML/")[[1]][2], "_")[[1]][2]
      
    } else {
      
      vals$params$method <- input$method
      
    }
    
    if (input$path.result == ""){
      
      vals$params$path.result <- gsub("mzML", "peaktable", vals$params$path.mzml)
    
    } else {
      
      vals$params$path.result <- paste0(input$path.result, "/")
      
    }
    
    vals$params$sample.pattern <- input$sample.pattern
    
    # Sample path
    # Put "No_data" if not preprocessing the mode
    vals$params$path.mzml.pos <- paste0(vals$params$path.mzml, "pos/")
    vals$params$path.mzml.neg <- paste0(vals$params$path.mzml, "neg/")
    
    # Library path
    if (input$path.lib == "") {
      
      vals$params$path.lib <- NULL
      
    } else {
      
      vals$params$path.lib <- input$path.lib
      
    }
    
    if (input$path.lib.is == "") {
      
      vals$params$path.lib.is <- NULL
      
    } else {
      
      vals$params$path.lib.is <- input$path.lib.is
      
    }
    
    # path.result <- vals$params$path.result
    # path.mzml.pos <- vals$params$path.mzml.pos
    # path.mzml.neg <- vals$params$path.mzml.neg
    # path.lib <- vals$params$path.lib
    # path.lib.is <- vals$params$path.lib.is

    
    ### General setup
    
    ### Prepare sample info
    source( "Script/modules/ms1_preprocessing/00_setup_de.R")
    vals$params$path.utils <- path.utils
    vals$params$path.mzmine <- path.mzmine
    
    source(paste0(path.root, "functions/preprocessing/prepare_sample_info.R"))
    
    #if (!dir.exists(path.result)) dir.create(path.result)
    R.utils::copyDirectory( "template/folder_result",
                        vals$params$path.result ) 
      
    if ( vals$params$path.mzml.pos != "No_data" ){

      sample.info.pos <-
        prepare_sample_info( path = vals$params$path.mzml.pos,
                             path.meta = vals$params$path.meta.pos,
                             meta.match.col = vals$params$meta.match.col,
                             sample.pattern = vals$params$sample.pattern,
                             standard.name = vals$params$standard.name,
                             qc.sample.type = qc.sample.type,
                             calibration.sample.type = calibration.sample.type,
                             mode = "pos",
                             path.result = vals$params$path.result,
                             prefix = "")
      
      # sample.info.cali.pos <-
      #   sample.info.all.pos[ sample.info.all.pos$Sample.type == "CA", ]
      # 
      # sample.info.pos <-
      #   sample.info.all.pos[ !sample.info.all.pos$Sample.type %in% c("CA", "Met", "sol"), ]
      
    }
    
    if ( vals$params$path.mzml.neg != "No_data" ){
      
      sample.info.neg <-
        prepare_sample_info( path = vals$params$path.mzml.neg,
                             path.meta = vals$params$path.meta.neg,
                             meta.match.col = vals$params$meta.match.col,
                             sample.pattern = vals$params$sample.pattern,
                             standard.name = vals$params$standard.name,
                             qc.sample.type = qc.sample.type,
                             calibration.sample.type = calibration.sample.type,
                             mode = "neg",
                             path.result = vals$params$path.result,
                             prefix = "")

      # sample.info.cali.neg <-
      #   sample.info.all.neg[ sample.info.all.neg$Sample.type == "CA", ]
      # 
      # sample.info.neg <-
      #   sample.info.all.neg[ !sample.info.all.neg$Sample.type %in% c("CA", "Met", "sol"), ]
      
    }
    
    vals$params$sample.info.pos <- sample.info.pos
    vals$params$sample.info.neg <- sample.info.neg
    
    vals$params$run.pos <- exists("sample.info.pos")
    vals$params$run.neg <- exists("sample.info.neg")
    
    if ( !is.null(vals$params$path.lib) ){
      
      lib <- list()
      
      lib[[method]]$pos <- read.xlsx( vals$params$path.lib, "POS" )
      lib[[method]]$neg <- read.xlsx( vals$params$path.lib, "NEG" )
      
    } else {
      
      load(paste0(path.root, "library/library.MS1.RData"))
      
    }
    
    if ( !is.null(vals$params$path.lib.is) ){
      
      lib.is <- list()
      
      lib.is[[method]]$pos <- read.xlsx( vals$params$path.lib.is, "POS" )
      lib.is[[method]]$neg <- read.xlsx( vals$params$path.lib.is, "NEG" )
      
    } else {
      
      load(paste0(path.root, "library/library.MS1.IS.RData"))

    }
    vals$params$lib.is <- lib.is
    
    source( paste0( path.utils, "utils_ms1_preprocessing_pipeline.R" ))
    source( paste0( path.utils, "utils_preprocessing.R" ))
    source( paste0( path.utils, "utils_qc.R" ))
    source( paste0( path.utils, "utils_normalization.R" ))
    
    vals$params$template <- template
    
    
    # save work space
    # run.pipeline <- vals$params$run.pipeline
    # path.result <- vals$params$path.result
    # method <- vals$params$method
    # path.mzml.pos <- vals$params$path.mzml.pos
    # path.mzml.neg <- vals$params$path.mzml.neg
    # run.pos <- vals$params$run.pos
    # run.neg <- vals$params$run.neg
    # lib.is <- vals$params$lib.is
    # path.utils <- vals$params$path.utils
    # template <- vals$params$template
    # path.mzmine <- vals$params$path.mzmine
    
    
    vals$output$output_Preprocessing_IS <- paste0( vals$params$path.result,
                                                   '03_01_Preprocessing_IS_', Sys.Date(), ".html")
    
    vals$output$output_QC_IS <- paste0( vals$params$path.result,
                                                '03_02_QC_IS_', Sys.Date(), ".html")
    
    vals$output$output_Preprocessing <- paste0( vals$params$path.result,
                                                '03_03_Preprocessing_', Sys.Date(), ".html")
    
    path.html <- substr(vals$params$path.result, 1, nchar(vals$params$path.result)-1 )
    addResourcePath("html", path.html)

  })
})


##### Preprocessing_IS
observeEvent(input$Preprocessing_IS_btn, {
  withBusyIndicatorServer("Preprocessing_IS_btn",{
    
    mzmine.mz.tol.pos <- vals$params$mz_tolerance
    mzmine.rt.tol.pos <- vals$params$rt_tolerance
    mzmine.min.peaks.in.row.pos <- input$mzmine.min.peaks.in.row.pos
    
    mzmine.mz.tol.neg <- mzmine.mz.tol.pos
    mzmine.rt.tol.neg <- mzmine.rt.tol.pos
    mzmine.min.peaks.in.row.neg <- mzmine.min.peaks.in.row.pos
    
    output_file <- paste0( vals$params$path.result,
                           '03_01_Preprocessing_IS_', Sys.Date(), ".html")
    
    run_preprocessing(

      rmarkdown_file = 'Script/modules/ms1_preprocessing/03_01_Preprocessing_IS.Rmd',
      output_file = output_file,

      mzmine.mz.tol.pos = mzmine.mz.tol.pos,
      mzmine.rt.tol.pos = mzmine.rt.tol.pos,
      mzmine.min.peaks.in.row.pos = mzmine.min.peaks.in.row.pos,
      mzmine.mz.tol.neg = mzmine.mz.tol.neg,
      mzmine.rt.tol.neg = mzmine.rt.tol.neg,
      mzmine.min.peaks.in.row.neg = mzmine.min.peaks.in.row.neg,

      run.pipeline = vals$params$run.pipeline,
      path.result = vals$params$path.result,
      method = vals$params$method,
      path.mzml.pos = vals$params$path.mzml.pos,
      path.mzml.neg = vals$params$path.mzml.neg,
      run.pos = vals$params$run.pos,
      run.neg = vals$params$run.neg,
      lib.is = vals$params$lib.is,
      template = vals$params$template,
      path.mzmine = vals$params$path.mzmine

    )
    
    vals$output$output_Preprocessing_IS <- output_file
    
  })
})

output$Preprocessing_IS_markdown <- renderUI({
  
  if (!is.null(vals$output$output_Preprocessing_IS)){
    
    output <- paste0("html/", stringr::str_split_i(vals$output$output_Preprocessing_IS, "/", -1))
    tags$iframe(
      seamless="seamless",
      src=output, width=html.width, height=html.height)
  }
  
})

##### QC_IS
observeEvent(input$QC_IS_btn, {
  withBusyIndicatorServer("QC_IS_btn",{
    
    output_file <- paste0( vals$params$path.result,
                           '03_02_QC_IS_', Sys.Date(), ".html")
    
    run_preprocessing(
      
      rmarkdown_file = paste0( vals$params$path.utils, '03_02_QC_IS.Rmd'),
      output_file = output_file,
      
      run.pipeline = vals$params$run.pipeline,
      path.result = vals$params$path.result,
      method = vals$params$method,
      path.mzml.pos = vals$params$path.mzml.pos,
      path.mzml.neg = vals$params$path.mzml.neg,
      run.pos = vals$params$run.pos,
      run.neg = vals$params$run.neg,
      lib.is = vals$params$lib.is,
      template = vals$params$template,
      path.mzmine = vals$params$path.mzmine,
      sample.info.pos = vals$params$sample.info.pos,
      sample.info.neg = vals$params$sample.info.neg,
      
      reference.type = input$reference.type, 
      figure_height = input$figure_height,
      path.peaktable.IS.pos = NULL,
      path.peaktable.IS.neg = NULL
      
    )
    
    vals$output$output_QC_IS <- output_file
    
  })
})

output$QC_IS_markdown <- renderUI({
  
  if (!is.null(vals$output$output_QC_IS)){
    
    output <- paste0("html/", stringr::str_split_i(vals$output$output_QC_IS, "/", -1))
    tags$iframe(
      seamless="seamless",
      src=output, width=html.width, height=html.height)
    
  }
  
})

##### Preprocessing
observeEvent(input$Preprocessing_btn, {
  withBusyIndicatorServer("Preprocessing_btn",{
    
    mzmine.mz.tol.pos <- vals$params$mz_tolerance
    mzmine.rt.tol.pos <- vals$params$rt_tolerance
    mzmine.min.peaks.in.row.pos <- input$mzmine.min.peaks.in.row.pos.2
    
    mzmine.mz.tol.neg <- mzmine.mz.tol.pos
    mzmine.rt.tol.neg <- mzmine.rt.tol.pos
    mzmine.min.peaks.in.row.neg <- mzmine.min.peaks.in.row.pos
    
    output_file <- paste0( vals$params$path.result,
                           '03_03_Preprocessing_', Sys.Date(), ".html")
    
    run_preprocessing(
      
      rmarkdown_file = 'Script/modules/ms1_preprocessing/03_03_Preprocessing.Rmd',
      output_file = output_file,
      
      mzmine.mz.tol.pos = mzmine.mz.tol.pos,
      mzmine.rt.tol.pos = mzmine.rt.tol.pos,
      mzmine.min.peaks.in.row.pos = mzmine.min.peaks.in.row.pos,
      mzmine.mz.tol.neg = mzmine.mz.tol.neg,
      mzmine.rt.tol.neg = mzmine.rt.tol.neg,
      mzmine.min.peaks.in.row.neg = mzmine.min.peaks.in.row.neg,
      precursor.include = input$precursor.include,
      
      run.pipeline = vals$params$run.pipeline,
      path.result = vals$params$path.result,
      method = vals$params$method,
      path.mzml.pos = vals$params$path.mzml.pos,
      path.mzml.neg = vals$params$path.mzml.neg,
      run.pos = vals$params$run.pos,
      run.neg = vals$params$run.neg,
      lib = vals$params$lib,
      template = vals$params$template,
      path.mzmine = vals$params$path.mzmine
      
    )
    
    vals$output$output_Preprocessing <- output_file
    
  })
})

output$Preprocessing_markdown <- renderUI({
  
  if (!is.null(vals$output$output_Preprocessing)){
    
    output <- paste0("html/", stringr::str_split_i(vals$output$output_Preprocessing, "/", -1))
    tags$iframe(
      seamless="seamless",
      src=output, width=html.width, height=html.height)
      
  }
  
})

##### Clean_peaktable
observeEvent(input$Clean_peaktable_btn, {
  withBusyIndicatorServer("Clean_peaktable_btn",{
    
    # mzmine.mz.tol.pos <- vals$params$mz_tolerance
    # mzmine.rt.tol.pos <- vals$params$rt_tolerance
    # mzmine.min.peaks.in.row.pos <- input$mzmine.min.peaks.in.row.pos.2
    # 
    # mzmine.mz.tol.neg <- mzmine.mz.tol.pos
    # mzmine.rt.tol.neg <- mzmine.rt.tol.pos
    # mzmine.min.peaks.in.row.neg <- mzmine.min.peaks.in.row.pos
    
    output_file <- paste0( vals$params$path.result,
                           '04_Clean_peaktable_', Sys.Date(), ".html")
    
    run_preprocessing(
      
      rmarkdown_file = 'Script/modules/ms1_preprocessing/04_Clean_peaktable.Rmd',
      output_file = output_file,
      
      mzmine.mz.tol.pos = mzmine.mz.tol.pos,
      mzmine.rt.tol.pos = mzmine.rt.tol.pos,
      mzmine.min.peaks.in.row.pos = mzmine.min.peaks.in.row.pos,
      mzmine.mz.tol.neg = mzmine.mz.tol.neg,
      mzmine.rt.tol.neg = mzmine.rt.tol.neg,
      mzmine.min.peaks.in.row.neg = mzmine.min.peaks.in.row.neg,
      precursor.include = input$precursor.include,
      
      run.pipeline = vals$params$run.pipeline,
      path.result = vals$params$path.result,
      method = vals$params$method,
      path.mzml.pos = vals$params$path.mzml.pos,
      path.mzml.neg = vals$params$path.mzml.neg,
      run.pos = vals$params$run.pos,
      run.neg = vals$params$run.neg,
      lib = vals$params$lib,
      template = vals$params$template,
      path.mzmine = vals$params$path.mzmine
      
    )
    
    vals$output$output_Clean_peaktable <- output_file
    
  })
})

output$Clean_peaktable_markdown <- renderUI({
  
  if (!is.null(vals$output$output_Clean_peaktable)){
    
    output <- paste0("html/", stringr::str_split_i(vals$output$output_Clean_peaktable, "/", -1))
    tags$iframe(
      seamless="seamless",
      src=output, width=html.width, height=html.height)
    
  }
  
})

##### Normalization_comparison
observeEvent(input$Normalization_comparison_btn, {
  withBusyIndicatorServer("Normalization_comparison_btn",{
    
    # mzmine.mz.tol.pos <- vals$params$mz_tolerance
    # mzmine.rt.tol.pos <- vals$params$rt_tolerance
    # mzmine.min.peaks.in.row.pos <- input$mzmine.min.peaks.in.row.pos.2
    # 
    # mzmine.mz.tol.neg <- mzmine.mz.tol.pos
    # mzmine.rt.tol.neg <- mzmine.rt.tol.pos
    # mzmine.min.peaks.in.row.neg <- mzmine.min.peaks.in.row.pos
    
    output_file <- paste0( vals$params$path.result,
                           '05_Normalization_comparison_', Sys.Date(), ".html")
    
    run_preprocessing(
      
      rmarkdown_file = 'Script/modules/ms1_preprocessing/05_Normalization_comparison.Rmd',
      output_file = output_file,
      
      mzmine.mz.tol.pos = mzmine.mz.tol.pos,
      mzmine.rt.tol.pos = mzmine.rt.tol.pos,
      mzmine.min.peaks.in.row.pos = mzmine.min.peaks.in.row.pos,
      mzmine.mz.tol.neg = mzmine.mz.tol.neg,
      mzmine.rt.tol.neg = mzmine.rt.tol.neg,
      mzmine.min.peaks.in.row.neg = mzmine.min.peaks.in.row.neg,
      precursor.include = input$precursor.include,
      
      run.pipeline = vals$params$run.pipeline,
      path.result = vals$params$path.result,
      method = vals$params$method,
      path.mzml.pos = vals$params$path.mzml.pos,
      path.mzml.neg = vals$params$path.mzml.neg,
      run.pos = vals$params$run.pos,
      run.neg = vals$params$run.neg,
      lib = vals$params$lib,
      template = vals$params$template,
      path.mzmine = vals$params$path.mzmine
      
    )
    
    vals$output$output_Normalization_comparison <- output_file
    
  })
})

output$Normalization_comparison_markdown <- renderUI({
  
  if (!is.null(vals$output$output_Normalization_comparison)){
    
    output <- paste0("html/", stringr::str_split_i(vals$output$output_Normalization_comparison, "/", -1))
    tags$iframe(
      seamless="seamless",
      src=output, width=html.width, height=html.height)
    
  }
  
})

##### Merge_and_map_names
observeEvent(input$Merge_and_map_names_btn, {
  withBusyIndicatorServer("Merge_and_map_names_btn",{
    
    # mzmine.mz.tol.pos <- vals$params$mz_tolerance
    # mzmine.rt.tol.pos <- vals$params$rt_tolerance
    # mzmine.min.peaks.in.row.pos <- input$mzmine.min.peaks.in.row.pos.2
    # 
    # mzmine.mz.tol.neg <- mzmine.mz.tol.pos
    # mzmine.rt.tol.neg <- mzmine.rt.tol.pos
    # mzmine.min.peaks.in.row.neg <- mzmine.min.peaks.in.row.pos
    
    output_file <- paste0( vals$params$path.result,
                           '06_Merge_and_map_names_', Sys.Date(), ".html")
    
    run_preprocessing(
      
      rmarkdown_file = 'Script/modules/ms1_preprocessing/06_Merge_and_map_names.Rmd',
      output_file = output_file,
      
      mzmine.mz.tol.pos = mzmine.mz.tol.pos,
      mzmine.rt.tol.pos = mzmine.rt.tol.pos,
      mzmine.min.peaks.in.row.pos = mzmine.min.peaks.in.row.pos,
      mzmine.mz.tol.neg = mzmine.mz.tol.neg,
      mzmine.rt.tol.neg = mzmine.rt.tol.neg,
      mzmine.min.peaks.in.row.neg = mzmine.min.peaks.in.row.neg,
      precursor.include = input$precursor.include,
      
      run.pipeline = vals$params$run.pipeline,
      path.result = vals$params$path.result,
      method = vals$params$method,
      path.mzml.pos = vals$params$path.mzml.pos,
      path.mzml.neg = vals$params$path.mzml.neg,
      run.pos = vals$params$run.pos,
      run.neg = vals$params$run.neg,
      lib = vals$params$lib,
      template = vals$params$template,
      path.mzmine = vals$params$path.mzmine
      
    )
    
    vals$output$output_Merge_and_map_names <- output_file
    
  })
})

output$Merge_and_map_names_markdown <- renderUI({
  
  if (!is.null(vals$output$output_Merge_and_map_names)){
    
    output <- paste0("html/", stringr::str_split_i(vals$output$output_Merge_and_map_names, "/", -1))
    tags$iframe(
      seamless="seamless",
      src=output, width=html.width, height=html.height)
    
  }
  
})