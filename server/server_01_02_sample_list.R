sample_list_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    output$download_sample_list_template2 <- downloadHandler(
      filename = function() {
        paste("Example_Sample_list2", "xlsx", sep = ".")
      },
      
      content = function(file) {
        file.copy("example_data/Example_01_01_Sample_list.xlsx", file)
      }
      
    )

    observeEvent(input$generate_sample_list2, {
      withBusyIndicatorServer(session$ns("generate_sample_list2"),{
        
      vals$setups$sample.list2 <- list()
      
      if (input$instrument == "Agilent"){
        plate.nr <- 8
      } else if (input$instrument == "Waters"){
        plate.nr <- 10
      } else {
        plate.nr <- 10000
      } 

      number.reverse <- FALSE
      number.side <- FALSE 
      
      if ( is.na(input$nr_subj_per_block1) ) {
        
        nr.subj.per.block1 <- 0
        
      } else {
        
        nr.subj.per.block1 <- input$nr_subj_per_block1
        
      }
      
      if (input$container_1 == "plate_96"){
        
        plate.x = as.character(1:12)
        plate.y = c('A', 'B', 'C', 'D', 'E', 'F', 'G', 'H') 
        
      } else if (input$container_1 == "box_81"){
        
        plate.x = as.character(1:9)
        plate.y = c('A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', "I") 
        
      } else if (input$container_1 == "box_100"){
        
        plate.x = as.character(1:10)
        plate.y = c('A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', "I", "J") 
      }

      sample_list1 <-
        generate_sample_rand_list( template = input$sample_list_input2$datapath,
                              sample.initial = c(),
                              sample.cycle = c(),
                              sample.final = c(),
                              cycle.size = 10000,
                              rand.method = input$rand_method1, # "complete" "block"
                              plate.x = plate.x,
                              plate.y = plate.y,
                              plate.nr = plate.nr,
                              one.vial = c(),
                              plate.separate = sapply(strsplit(input$qc_nr, ";")[[1]], function(x) trimws(strsplit(x, ",")[[1]][1])),
                              nr.subj.per.block = nr.subj.per.block1,
                              sample.position.fixed = FALSE,
                              number.reverse = number.reverse,
                              number.side = number.side,
                              project = input$project_code,
                              method = input$ms_method,
                              date = input$date,
                              qc_nr = input$qc_nr) 
      
      if ("grp" %in% names(sample_list1$rand.check)){
        sample_list_rand_1 <- 
          sample_list1$rand.check %>% 
          select(-grp)%>% 
          ungroup() %>% 
          group_by(qc_type) %>% 
          mutate(CBMR_name = if_else(qc_type != "Sample",
                                     paste0(input$project_code, "_", Name, row_number()),
                                     paste0(input$project_code, "_S", row_number())))
      } else {
        sample_list_rand_1 <- 
          sample_list1$rand.check %>% 
          ungroup() %>% 
          group_by(qc_type) %>% 
          mutate(CBMR_name = if_else(qc_type != "Sample",
                                     paste0(input$project_code, "_", Name, row_number()),
                                     paste0(input$project_code, "_S", row_number())))
      }
      
      position_sheet <- 
        sample_list1$sample.list.pos[, "Vial", drop = FALSE]
      
      sample_list_rand_1 <- 
        cbind(sample_list_rand_1, position_sheet)
      
      if ( is.na(input$nr_subj_per_block2) ) {
        
        nr.subj.per.block2 <- 0
        
      } else {
        
        nr.subj.per.block2 <- input$nr_subj_per_block2
        
      }
      
      if (input$container_2 == "plate_96_2"){
        
        plate.x = as.character(1:12)
        plate.y = c('A', 'B', 'C', 'D', 'E', 'F', 'G', 'H') 
        
      } else if (input$container_2 == "rack_48"){
        
        plate.x = as.character(1:8)
        plate.y = c('A', 'B', 'C', 'D', 'E', 'F') 
        
      } else if (input$container_2 == "rack_54"){
        
        plate.x = as.character(1:9)
        plate.y = c('A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', "I") 
        
      }
      
      index <- match("CBMR_name", colnames(sample_list_rand_1))
      sample_list_new <- 
        sample_list_rand_1[, 1:index] %>% 
        filter(qc_type == "Sample") %>% 
        rowwise() %>% 
        mutate(Name = strsplit(CBMR_name, "_")[[1]][2]) %>%
        ungroup() %>% 
        select(-c(CBMR_name, qc_type))
        
      sample_list2 <-
        generate_sample_rand_list( template = sample_list_new,
                              sample.initial = c(),
                              sample.cycle = c(),
                              sample.final = c(),
                              cycle.size = 10000,
                              rand.method = input$rand_method2, # "complete" "block"
                              plate.x = plate.x,
                              plate.y = plate.y,
                              plate.nr = plate.nr,
                              one.vial = c(),
                              plate.separate = c(),
                              nr.subj.per.block = nr.subj.per.block2,
                              sample.position.fixed = FALSE,
                              number.reverse = number.reverse,
                              number.side = number.side,
                              project = input$project_code,
                              method = input$ms_method,
                              date = input$date) 
      
      run_seq <- 
        sample_list2$rand.check %>% 
        select(Name) %>% 
        ungroup() %>% 
        mutate(LC_sequence = row_number())
      
      sample_list_rand_2 <-
        sample_list_rand_1 %>% 
        rowwise() %>% 
        mutate(match_name = strsplit(CBMR_name, "_")[[1]][2]) %>% 
        ungroup() %>% 
        full_join(run_seq, by = c("match_name" = "Name")) %>% 
        left_join(sample_list2$sample.list.pos[, c("Name", "Sample_name")], by = c("match_name" = "Name")) %>% 
        dplyr::rename(Sample_name_pos = Sample_name) %>% 
        left_join(sample_list2$sample.list.neg[, c("Name", "Sample_name")], by = c("match_name" = "Name")) %>% 
        dplyr::rename(Sample_name_neg = Sample_name) %>% 
        group_by(Name) %>% 
        mutate(bio_rep = case_when( Name %in% input$one.vial ~ 1,
                                    TRUE                     ~ as.numeric(row_number()) ),
               tech_rep = case_when( Name %in% input$one.vial ~ as.numeric(row_number()),
                                     TRUE                     ~ 1 ),
               Sample_name_pos2 = paste(input$project_code, paste0(input$ms_method, "p"), input$date, "000", Name, bio_rep, tech_rep,
                                   sep = "_"),
               Sample_name_pos = if_else(is.na(Sample_name_pos), Sample_name_pos2, Sample_name_pos),
               Sample_name_neg2 = paste(input$project_code, paste0(input$ms_method, "n"), input$date, "000", Name, bio_rep, tech_rep,
                                        sep = "_"),
               Sample_name_neg = if_else(is.na(Sample_name_neg), Sample_name_neg2, Sample_name_neg)) %>% 
        ungroup() %>% 
        select(-c(match_name, bio_rep, tech_rep, Sample_name_pos2, Sample_name_neg2)) 
      
      if (input$instrument == "Agilent"){
        sample_list_rand <- 
          sample_list_rand_2
        
      } else if (input$instrument == "Waters"){
        sample_list_rand <- 
          sample_list_rand_2 %>% 
          rowwise() %>% 
          mutate(Vial = paste0(strsplit(Vial, "-")[[1]][1], ":",
                               strsplit(Vial, "-")[[1]][2], ",",
                               strsplit(Vial, "-")[[1]][3])) %>% 
          ungroup()
        }
      
      vals$setups$sample.list2$sample_list_rand <- sample_list_rand
      })
    })

    output$download_sample_list2 <- downloadHandler(
      filename = function() {
        paste("Sample_list", "xlsx", sep = ".")
      },
      
      content = function(file) {
        
        wb <- createWorkbook()
        
        addWorksheet(wb, "Sample_list")
        writeData(wb, "Sample_list", vals$setups$sample.list2$sample_list_rand)
        
        saveWorkbook(wb, file = file)
        
      }
      
    )
  })
}
