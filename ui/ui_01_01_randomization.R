randomization_ui <- function(id) {
  ns <- NS(id)
  # Use unnamed list choices to avoid jsonlite named-vector warnings in selectize
  sample_types_ui <- as.list(unname(sample_types))

  tabPanel("Randomization",
    useShinyjs(),
    tags$style(appCSS),
    sidebarLayout(
      sidebarPanel( width = 4,
        tags$span(style="color:#72bcd4;font-size:18px", "Upload"),
        
        br(),
        br(),    
        
        downloadButton(ns("download_sample_list_template"), "Download example"),
        
        br(),
        br(),
        
        fileInput(ns("sample_list_input"), "Original sample name file (required):",
                  accept = ".xlsx"
        ),

        textInput(ns("override_project"), "Project", value = "MP123"),
        textInput(ns("override_method"), "Method", value = "LIP"),
        textInput(ns("override_date"), "Date (e.g. 10112021)", value = "10112021"),
        
        
        tags$span(style="color:#72bcd4;font-size:18px", "Set QC samples"),
        
        br(),    
        br(),   
        
          selectizeInput(ns("sample_initial"), "Initial block of samples", 
               choices = sample_types_ui, multiple = TRUE,
                       selected = c("sol", "BL", "NIST", "PO", "PO-12-5", "PO-25", "PO-50", "PO-100")), 
        
        selectizeInput(ns("sample_cycle"), "Cycle block of samples", 
               choices = sample_types_ui, multiple = TRUE,
                       selected = c("sol", "BL", "CP", "PO")), 
        
        selectizeInput(ns("sample_final"), "Final block of samples", 
               choices = sample_types_ui, multiple = TRUE,
                       selected = c("sol", "BL", "NIST", "PO", "PO-12-5", "PO-25", "PO-50", "PO-100")), 
        
        br(),
        tags$span(style="color:#72bcd4;font-size:18px", "Customize plate"),
        
        br(),    

          selectizeInput(ns("one_vial"), "Samples with one vial", 
               choices = sample_types_ui, multiple = TRUE,
                       selected = c("sol")), 
        
        selectizeInput(ns("plate_separate"), "Samples in separate plate", 
             choices = sample_types_ui, multiple = TRUE,
                 selected = c("BL", "NIST", "CP")), 
        
        sliderInput(ns("cycle_size"), label = "Cycle size", min = 1, max = 200, value = 8),
        
        selectizeInput(ns("plate_type"), "Plate type", 
                 choices = c("54 well", "96 well"), multiple = FALSE,
                 selected = "54 well"), 
    
        br(),
        
        tags$span(style="color:#72bcd4;font-size:18px", "Randomization"),
        
        br(),    
        br(), 
        
        selectizeInput(ns("block_vars"), "Covariates to balance", 
                 choices = NULL, multiple = TRUE, selected = NULL,
                 options = list(placeholder = "Select columns after uploading file")),

        radioButtons(ns("rand_method"), "Randomization method",
               choices = c("None"                   = "none",
               "Complete randomization" = "complete",
               "Block randomization"    = "block"
               ),
               selected = "complete"),      
       
        conditionalPanel(condition = sprintf("input['%s'] == 'block'", ns("rand_method")),
             numericInput(ns("nr_subj_per_block"), "Number of subjects in each block", 3, min = 0, max = 1000)
        ),

        br(),
        br(),    
        
        withBusyIndicatorUI(
          actionButton(ns("generate_sample_list"),
                       "Generate sample list",
                       class = "btn-primary")
        ),
        
        br(),
        
        downloadButton(ns("download_sample_list"), "Download sample list")


        #bookmarkButton()
        
      ),
     
      mainPanel(

        h3("Randomization overview"),
        helpText("This module generates randomized sample layouts (randomized sequence and plate positions) based on an input sample name file and user-defined settings. 
        The generated layouts can be exported as xlsx files for data acquisition."),

        br(),


        h4("Original sample name file"),
        helpText("File must include Name column and optionally columns for covariates to balance (e.g. Group, Treatment)."),
        helpText("If you have multiple samples from the same subject, include a Subject column to enable block randomization."),
        helpText("If in doubt, download the example template and fill it."),
        
        br(),
       
        h4("Set QC samples"),
        helpText("Initial block: placed at the very start; Final block: appended at the end."),
        helpText("Cycle block: inserted every 'Cycle size' samples through the run."),
        
        br(),
        
        h4("Sample type"),
        helpText("sol: solvent"),
        helpText("BL: extraction blank"),
        helpText("PO: pool"),
        helpText("PO1205, PO25, PO50, PO200: pool sample with different dilution"),
        helpText("CP: clinical pool"), 
        helpText("BP: batch pool"), 
        helpText("NIST: NIST SRM 1950 plasma"),
        helpText("CAL: calibration curve"),
        
        
        br(),

        h4("Customize plate"),
        helpText("If samples already have fixed positions, provide column 'Position' in the upload."),
        helpText("one.vial samples: reuse the same well for all technical replicates."),
        helpText("plate.separate samples: stay on separate plates."),
        
        br(),
        
        h4("Randomization"),
        helpText("None: keep input order."),
        helpText("Complete: shuffle all rows."),
        helpText("Block: keep all samples of a Subject together; subjects are shuffled within blocks of size you set."),
        helpText("Covariates: select columns to balance."),
      )
    )
  )
}
