randomization_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    output$download_sample_list_template <- downloadHandler(
      filename = function() {
        paste("Example_Sample_list", "xlsx", sep = ".")
      },
      
      content = function(file) {
        file.copy("example_data/Example_01_00_Sample_list.xlsx", file)
      }
      
    )

    observeEvent(input$sample_list_input, {
      req(input$sample_list_input$datapath)
      cols <- tryCatch(
        names(openxlsx::read.xlsx(input$sample_list_input$datapath, sheet = 1, detectDates = FALSE)),
        error = function(e) character(0)
      )
      # Exclude required/meta columns from covariate choices
      block_choices <- setdiff(cols, c("Name", "Project", "Method", "Date", "Position"))
      updateSelectizeInput(session, "block_vars", choices = as.list(unname(block_choices)), server = TRUE)
    })

    observeEvent(input$generate_sample_list, {
      withBusyIndicatorServer(session$ns("generate_sample_list"),{
        
      vals$setups$sample.list <- list()

      req(nzchar(input$override_project), nzchar(input$override_method), nzchar(input$override_date))
      
      sample.initial <- sapply(input$sample_initial, function(x) {strsplit(x,"_")[[1]][1]})
      sample.cycle <- sapply(input$sample_cycle, function(x) {strsplit(x,"_")[[1]][1]})
      sample.final <- sapply(input$sample_final, function(x) {strsplit(x,"_")[[1]][1]})
      one.vial <- unique(sapply(input$one_vial, function(x) {strsplit(x,"_")[[1]][1]}))
      plate.separate <- unique(sapply(input$plate_separate, function(x) {strsplit(x,"_")[[1]][1]}))
      if ( is.na(input$nr_subj_per_block) ) {
        
        nr.subj.per.block <- NULL
        
      } else {
        
        nr.subj.per.block <- input$nr_subj_per_block
        
      }
      
      if (input$plate_type == "54 well"){
        
        plate.x = as.character(1:9)
        plate.y = c('A', 'B', 'C', 'D', 'E', 'F') 
      
      } else if (input$plate_type == "96 well"){
        
        plate.x = as.character(1:12)
        plate.y = c('A', 'B', 'C', 'D', 'E', 'F', 'G', 'H') 
      }
      
      rand.method <- input$rand_method
      # Normalize block vars to plain character vector without names to avoid selectize naming
      block.vars <- unname(unlist(input$block_vars))
      project.override <- input$override_project
      method.override <- input$override_method
      date.override <- input$override_date

      sample_list <- tryCatch(
        generate_sample_list( template = input$sample_list_input$datapath,
                              block.vars = block.vars,
                              rand.method = rand.method,
                              subject.var = "Subject",
                              subjects.per.block = nr.subj.per.block,
                              sample.initial = sample.initial,
                              sample.cycle = sample.cycle,
                              sample.final = sample.final,
                              cycle.size = input$cycle_size,
                              plate.x = plate.x,
                              plate.y = plate.y,
                              one.vial = one.vial,
                              plate.separate = plate.separate,
                              project.override = project.override,
                              method.override = method.override,
                              date.override = date.override,
                              seed = NULL),
        error = function(e) {
          msg <- conditionMessage(e)
          details <- paste(capture.output(str(e)), collapse = "\n")
          calls <- paste(capture.output(print(sys.calls())), collapse = "\n")
          message("generate_sample_list error: ", msg, "\n", details, "\nCalls:\n", calls)
          showNotification(paste("Randomization failed:", msg), type = "error", duration = NULL)
          stop(e)
        }
      )

      vals$setups$sample.list$pos <- sample_list$sample.list.pos
      vals$setups$sample.list$neg <- sample_list$sample.list.neg
      vals$setups$sample.list$rack.position <- sample_list$rack.position
      vals$setups$sample.list$rand.check <- sample_list$rand.check
      #vals$setups$sample.list <- sample.list
      
      })
    })

    output$download_sample_list <- downloadHandler(
      filename = function() {
        paste("Sample_list", "xlsx", sep = ".")
      },
      
      content = function(file) {
        
        wb <- createWorkbook()
        
        addWorksheet(wb, "Sample_list_POS")
        writeData(wb, "Sample_list_POS", vals$setups$sample.list$pos)
        
        addWorksheet(wb, "Sample_list_NEG")
        writeData(wb, "Sample_list_NEG", vals$setups$sample.list$neg)
        
        addWorksheet(wb, "Rack_position")
        writeData(wb, "Rack_position", as.data.frame(vals$setups$sample.list$rack.position))
        
        addWorksheet(wb, "Rand_check")
        writeData(wb, "Rand_check", as.data.frame(vals$setups$sample.list$rand.check))
        
        saveWorkbook(wb, file = file)
        
      }
      
    )
  })
}
