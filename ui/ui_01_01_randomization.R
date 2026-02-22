tabPanel("Randomization",
  useShinyjs(),
  tags$style(appCSS),
  tags$div(
      class = "jumbotron",
      tags$div(
          class = "container",
          fluidRow(
              column(7, h1("Data explorer"))
          ),
          p("CBMR Metabolomics Platform")
  
      )
  ),
  sidebarLayout(
    sidebarPanel( width = 4,
      tags$span(style="color:#72bcd4;font-size:18px", "Upload"),
      
      br(),
      br(),    
      
      downloadButton("download_sample_list_template", "Download example"),
      
      br(),
      br(),
      
      fileInput("sample_list_input", "Original sample name file (required):",
                accept = ".xlsx"
      ),
      
      
      tags$span(style="color:#72bcd4;font-size:18px", "Set QC samples"),
      
      br(),    
      br(),   
      
      selectizeInput("sample_initial", "Initial block of samples", 
                     choices = sample_types, multiple = TRUE,
                     selected = c()), 
      
      selectizeInput("sample_cycle", "Cycle block of samples", 
                     choices = sample_types, multiple = TRUE,
                     selected = c()), 
      
      selectizeInput("sample_final", "Final block of samples", 
                     choices = sample_types, multiple = TRUE,
                     selected = c()), 
      
      br(),
      tags$span(style="color:#72bcd4;font-size:18px", "Customize plate"),
      
      br(),    

      checkboxInput("fixed_position", "Samples have fixed positions in the uploaded sample list", FALSE),
      
      selectizeInput("one_vial", "Samples with one vial", 
                     choices = sample_types, multiple = TRUE,
                     selected = c("sol")), 
      
      selectizeInput("plate_separate", "Samples in separate plate", 
                     choices = sample_types, multiple = TRUE,
                     selected = ""), 
      
      sliderInput("cycle_size", label = "Cycle size", min = 1, max = 200, value = 8),
      
      selectizeInput("plate_type", "Plate type", 
                     choices = c("54 well", "96 well"), multiple = FALSE,
                     selected = "54 well"), 
      
      radioButtons("arrange_by", "Layout",
                   choices = c("Numbers on the side" = "number_side",
                               "Letters on the side" = "letter_side"
                   ),
                   selected = "letter_side"), 
      
      numericInput("plate_nr", "Maxium number of plate", 6, min = 1, max = 1000),
  
      br(),
      
      tags$span(style="color:#72bcd4;font-size:18px", "Randomization"),
      
      br(),    
      br(), 
      
      radioButtons("rand_method", "Randomization method",
                   choices = c("None"                   = "none",
                               "Complete randomization" = "complete",
                               "Block randomization"    = "block"
                   ),
                   selected = "none"),      
     
      conditionalPanel(condition = sprintf("input['%s'] == 'block'", "rand_method"),
                       numericInput("nr_subj_per_block", "Number of subjects in each block", 3, min = 0, max = 1000),
                       
      ),

      br(),
      br(),    
      
      withBusyIndicatorUI(
        actionButton("generate_sample_list",
                     "Generate sample list",
                     class = "btn-primary")
      ),
      
      br(),
      
      downloadButton("download_sample_list", "Download sample list")


      #bookmarkButton()
      
    ),
   
    mainPanel(

      h4("Original sample name file: "),
      helpText(" "),
      helpText("xlsx file should contain at least four columns - Name, Project, Method, Date"),
      helpText("1. Name: put sample names in this column"),
      helpText("2. Project, Method, Date only need input in the first row"),
      helpText("3. Method should be filled in without ionization mode"),
      helpText("4. Date should be in the format DDMMYYYY, e.g. 10112021"),
      helpText("5. If in doubt, download the template and fill in"),
      
      br(),
     
      h4("Set QC samples: "),
      helpText(" "),
      helpText("Initial block of samples: samples at the beginning of the run"),
      helpText("Cycle block of samples: samples repeating during the run"),
      helpText("Final block of samples: samples at the end of the run"),
      helpText("Cycle size: number of samples between cycle blocks"),
      
      br(),
      
      h4("Sample type: "),
      helpText(" "),
      helpText("sol: solvent"),
      helpText("BL: extraction blank"),
      helpText("PO: pool"),
      helpText("PO-12-5, PO-25, PO-50, PO-100: pool sample with different dilution"),
      helpText("CP: clinical pool"), 
      helpText("BP: batch pool"), 
      helpText("NIST: NIST SRM 1950 plasma"),
      helpText("CAL: calibration curve"),
      helpText("IQ: QC samples"),
      helpText("M-Mix: Master mix"),
      
      
      br(),

      h4("Customize plate: "),
      helpText(" "),
      helpText("If samples already have fixed positions on the plate, these information should be provided in column 'Position' in the uploaded sample name file"),
      
      br(),
      
      h4("Block randomization: "),
      helpText(" "),
      helpText("Extra columns with stratum variables need to be provided in the sample name file"),
      helpText("If subject is used as stratum, it should be provided in column 'Subject' in the uploaded sample name file"),
      helpText("The name for within subject factors* should start with 'withinS_' in the uploaded sample name file"),
      helpText("*within subject factors: if the same subject has samples covering different levels of the factor, then this is a within subject factor."),
      helpText("*Such as if the subject has samples at different time point, then time is a within subject factor.")
    )
  )
)
