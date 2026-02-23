match_library_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    #####--------------------------- In house library ------------------------ #####

    output$download_all_compounds <- downloadHandler(
      filename = function() {
        paste0("All_compounds_", Sys.Date(), ".xlsx")
      },
      
      content = function(file) {
        files <- list.files("example_data/library/", full.names = TRUE)
        file.copy(files[grep("All_compounds_", files)[1]], file)
      }
      
    )

    output$download_rp_library <- downloadHandler(
      filename = function() {
        paste0("RP_library_", Sys.Date(), ".xlsx")
      },
      
      content = function(file) {
        files <- list.files("example_data/library/", full.names = TRUE)
        file.copy(files[grep("RP_library_", files)[1]], file)
      }
      
    )

    output$download_lip_library <- downloadHandler(
      filename = function() {
        paste0("LIP_library_", Sys.Date(), ".xlsx")
      },
      
      content = function(file) {
        files <- list.files("example_data/library/", full.names = TRUE)
        file.copy(files[grep("LIP_library_", files)[1]], file)
      }
      
    )

    output$download_hilic_library <- downloadHandler(
      filename = function() {
        paste0("HILIC_library_", Sys.Date(), ".xlsx")
      },
      
      content = function(file) {
        files <- list.files("example_data/library/", full.names = TRUE)
        file.copy(files[grep("HILIC_library_", files)[1]], file)
      }
      
    )

    output$download_hilic2_library <- downloadHandler(
      filename = function() {
        paste0("HILIC2_library_", Sys.Date(), ".xlsx")
      },
      
      content = function(file) {
        files <- list.files("example_data/library/", full.names = TRUE)
        file.copy(files[grep("HILIC2_library_", files)[1]], file)
      }
      
    )

    output$download_gc_library <- downloadHandler(
      filename = function() {
        paste0("GC_library_", Sys.Date(), ".xlsx")
      },
      
      content = function(file) {
        files <- list.files("example_data/library/", full.names = TRUE)
        file.copy(files[grep("GC_library_", files)[1]], file)
      }
      
    )

    output$download_match_library_example <- downloadHandler(
      filename = function() {
        paste("Example_Match_library", "xlsx", sep = ".")
      },
      
      content = function(file) {
        file.copy("example_data/Example_02_00_RP_library.xlsx", file)
      }
      
    )

    observeEvent(input$match_peaklist_library_id, {
      withBusyIndicatorServer(session$ns("match_peaklist_library_id"),{
        
      lib <- readRDS("example_data/library/library.MS1.rds")
      
      matched.list <-
        match_library_id( peaklist = input$peak_table_input$datapath,
                          lib = lib[[input$choose_library]]) 

      vals$peaklist <- matched.list
      vals$match_output_tbl$pos <- matched.list$pos
      vals$match_output_tbl$neg <- matched.list$neg  
      })
    })

    observeEvent(input$match_peaklist_library_rtmz, {
      withBusyIndicatorServer(session$ns("match_peaklist_library_rtmz"),{
        
        lib <- readRDS("example_data/library/library.MS1.rds")
        
        sheets <- openxlsx::getSheetNames(input$peak_table_input$datapath)
        
        matched.list <- list()
        if ("POS" %in% sheets){
          
          input.pos <- openxlsx::read.xlsx(input$peak_table_input$datapath, sheet = "POS")
          lib.pos <- lib[[input$choose_library]]$pos
          
          matched.list$pos <- 
            match_library( feature_info = input.pos,
                           rt_tolerance = input$rt_tolerance,
                           mz_tolerance = input$mz_tolerance,
                           library_file = lib.pos)
          
        } else {
          
        matched.list$pos <- data.frame()
          
        }
        
        if ("NEG" %in% sheets){
          
          input.neg <- openxlsx::read.xlsx(input$peak_table_input$datapath, sheet = "NEG")
          lib.neg <- lib[[input$choose_library]]$neg
          
          matched.list$neg <- 
            match_library( feature_info = input.neg,
                           rt_tolerance = input$rt_tolerance,
                           mz_tolerance = input$mz_tolerance,
                           library_file = lib.neg)
          
        } else {
          
          matched.list$neg <- data.frame()
          
        }
        
        vals$peaklist <- matched.list
        vals$match_output_tbl$pos <- matched.list$pos
        vals$match_output_tbl$neg <- matched.list$neg
        
      })
    })

    output$download_matched_table <- downloadHandler(
      filename = function() {
        paste("Matched_peaktable", "xlsx", sep = ".")
      },
      
      content = function(file) {
        
        wb <- createWorkbook()
        
        addWorksheet(wb, "POS")
        writeData(wb, "POS", vals$peaklist$pos)
        
        addWorksheet(wb, "NEG")
        writeData(wb, "NEG", vals$peaklist$neg)
        
        saveWorkbook(wb, file)

      }
      
    )

    observeEvent(input$show_all_compounds, {
      withBusyIndicatorServer(session$ns("show_all_compounds"),{
        
        all.compounds <- readRDS("example_data/library/all.compounds.rds")
        
        vals$match_output_tbl$met <- all.compounds$met
        vals$match_output_tbl$lip <- all.compounds$lip
        
      })
    })

    output$match_output_tbl_met <- renderDataTable({
      
      if (!is.null(vals$match_output_tbl$met)){
        tbl <- vals$match_output_tbl$met
        datatable(tbl)
      }
      
    })

    output$match_output_tbl_lip <- renderDataTable({

      if (!is.null(vals$match_output_tbl$lip)){
        tbl <- vals$match_output_tbl$lip
        datatable(tbl)
      }
      
    })
  })
}
