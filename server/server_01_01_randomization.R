
#####--------------------------- Randomization --------------------------- #####

output$download_sample_list_template <- downloadHandler(
  filename = function() {
    paste("Example_Sample_list", "xlsx", sep = ".")
  },
  
  content = function(file) {
    file.copy("example_data/Example_01_00_Sample_list.xlsx", file)
  }
  
)

observeEvent(input$generate_sample_list, {
  withBusyIndicatorServer("generate_sample_list",{
    
  vals$setups$sample.list <- list()
  
  sample.initial <- sapply(input$sample_initial, function(x) {strsplit(x,"_")[[1]][1]})
  sample.cycle <- sapply(input$sample_cycle, function(x) {strsplit(x,"_")[[1]][1]})
  sample.final <- sapply(input$sample_final, function(x) {strsplit(x,"_")[[1]][1]})
  one.vial <- unique(sapply(input$one_vial, function(x) {strsplit(x,"_")[[1]][1]}))
  plate.separate <- unique(sapply(input$plate_separate, function(x) {strsplit(x,"_")[[1]][1]}))
  
  if ( is.na(input$plate_nr) ) {
    
    plate.nr <- 10000
    
  } else {
    
    plate.nr <- input$plate_nr
    
  }

  if ( is.na(input$nr_subj_per_block) ) {
    
    nr.subj.per.block <- 0
    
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
  
  if (input$arrange_by == "number_side"){
    
    number.reverse = TRUE
    number.side = TRUE    
  } else if (input$arrange_by == "letter_side"){
    
    number.reverse = FALSE
    number.side = FALSE    
  } 

  sample_list <-
    generate_sample_list( template = input$sample_list_input$datapath,
                          sample.initial = sample.initial,
                          sample.cycle = sample.cycle,
                          sample.final = sample.final,
                          cycle.size = input$cycle_size,
                          rand.method = input$rand_method, # "complete" "block"
                          plate.x = plate.x,
                          plate.y = plate.y,
                          plate.nr = plate.nr,
                          one.vial = one.vial,
                          plate.separate = plate.separate,
                          nr.subj.per.block = nr.subj.per.block,
                          sample.position.fixed = input$fixed_position,
                          number.reverse = number.reverse,
                          number.side = number.side) 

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
