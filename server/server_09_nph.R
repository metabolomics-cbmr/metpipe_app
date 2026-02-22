##### Functions
source("utils/functions/identification/nph_identification.R")


##### Workflow 1

observeEvent(input$nph1_mz_btn,{
  withBusyIndicatorServer("nph1_mz_btn", {
    
    mz <- input$nph1_mz
    nph <- input$nph1_nph
    db <- input$nph1_bd
    ppm <- input$nph1_ppm
    
    result <-
      nph_identification_w1(
          mz = mz, # m/z of derivatised pesudomolecular ion [M-H]-
          nph = nph, # number of -NPH addition: "1", "2"
          db = db, # databases to use: "PubChem", "KEGG"
          ppm = ppm # mz tolerance
        )
    
    vals$wf1 <- result$result
    
  })
})

### Table

output$nph1_summary_table <- renderDataTable(
  datatable(vals$wf1)
)

### download
output$download_nph1 <- downloadHandler(filename = function() {
  paste("nph1_annotation_", Sys.Date(), ".csv", sep="")
}, content = function(file) {
  
  write.table(vals$wf1, sep = ";", row.names = FALSE, file = file)
})

##### Workflow 2

observeEvent(input$nph2_mz_btn,{
  withBusyIndicatorServer("nph2_mz_btn", {
    
    formula <- input$nph2_formula
    nph <- input$nph2_nph
    db <- input$nph2_bd
    ppm <- input$nph2_ppm
    
    
    if (nph == "1") {
      
      oddeven <- input$nph2_oddeven_1
      
    } else if (nph == "2") {
      
      oddeven <- input$nph2_oddeven_2
      
    }
    
    result <-
      nph_identification_w2(
          formula = formula, # Formula of derivatised pesudomolecular ion [M-H]-
          nph = nph, # number of -NPH addition: "1", "2"
          db = db, # databases to use: "PubChem", "KEGG"
          ppm = ppm, # mz tolerance
          o_nr = oddeven # Number of O in metabolite: "Odd", "Even"
        )
    
    vals$wf2 <- result$result
    
  })
})

### Table

output$nph2_summary_table <- renderDataTable(
  datatable(vals$wf2)
)

### download
output$download_nph2 <- downloadHandler(filename = function() {
  paste("nph2_annotation_", Sys.Date(), ".csv", sep="")
}, content = function(file) {
  
  write.table(vals$wf2, sep = ";", row.names = FALSE, file = file)
})