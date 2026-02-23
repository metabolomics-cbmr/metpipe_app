sample_list_ui <- function(id) {
  ns <- NS(id)

  tabPanel("Sample list",
    useShinyjs(),
    tags$style(appCSS),

    sidebarLayout(
      sidebarPanel( width = 4,
        tags$span(style="color:#72bcd4;font-size:18px", "Upload"),
        
        br(),
        br(),    
        
        downloadButton(ns("download_sample_list_template2"), "Download example"),
        
        br(),
        br(),
        
        fileInput(ns("sample_list_input2"), "Original sample name file (required):",
                  accept = ".xlsx"
        ),
        
        tags$span(style="color:#72bcd4;font-size:18px", "Project"),
        
        br(), 
        
        textInput(ns("project_code"), "Project code", value = "MP"),
        textInput(ns("ms_method"), "MS method", value = ""),
        textInput(ns("date"), "Date", value = ""),
        
        tags$span(style="color:#72bcd4;font-size:18px", "First randomization (for sample extraction)"),
        
        br(),
        
        radioButtons(ns("container_1"), "Container",
                     choices = c("Plate 96 well" = "plate_96",
                                 "Box 81" = "box_81",
                                 "Box 100" = "box_100"
                     ),
                     selected = "plate_96"),
        
        br(),    
        
        radioButtons(ns("rand_method1"), "Randomization method",
                     choices = c("None"                   = "none",
                                 "Complete randomization" = "complete",
                                 "Block randomization"    = "block"
                     ),
                     selected = "none"),      
        
        conditionalPanel(condition = sprintf("input['%s'] == 'block'", ns("rand_method1")),
                         numericInput(ns("nr_subj_per_block1"), "Number of subjects in each block", 3, min = 0, max = 1000),
                         
        ),
        
        br(),
        tags$span(style="color:#72bcd4;font-size:18px", "Second randomization (for sample running)"),
        
        br(),    

        radioButtons(ns("container_2"), "Container",
                     choices = c("Rack 48 well" = "rack_48",
                                 "Rack 54 well" = "rack_54",
                                 "Plate 96 well" = "plate_96_2"
                     ),
                     selected = "plate_96_2"),
        
        br(),    
        
        radioButtons(ns("rand_method2"), "Randomization method",
                     choices = c("None"                   = "none",
                                 "Complete randomization" = "complete",
                                 "Block randomization"    = "block"
                     ),
                     selected = "none"),      
        
        conditionalPanel(condition = sprintf("input['%s'] == 'block'", ns("rand_method2")),
                         numericInput(ns("nr_subj_per_block2"), "Number of subjects in each block", 3, min = 0, max = 1000),
                         
        ),
        
        br(),
        tags$span(style="color:#72bcd4;font-size:18px", "QC samples"),
        
        br(), 
        textInput(ns("qc_nr"), "QC samples (Name, Number)", value = "PO, 20; sol, 20; NIST, 10; CA, 10"),
        
        
        br(),
        tags$span(style="color:#72bcd4;font-size:18px", "Instrument setting"),
        
        br(), 
        radioButtons(ns("instrument"), "Instrument",
                     choices = c("Agilent" = "Agilent",
                                 "Waters"  = "Waters"
                     ),
                     selected = "Agilent"),   
        
        br(),
        
        # numericInput(ns("plate_nr"), "Maximum number of plate/rack in the instrument", 8, min = 1, max = 1000),
        # 
        # br(),
        
        withBusyIndicatorUI(
          actionButton(ns("generate_sample_list2"),
                       "Generate sample list",
                       class = "btn-primary")
        ),
        
        br(),
        
        downloadButton(ns("download_sample_list2"), "Download sample list")


        #bookmarkButton()
        
      ),
     
      mainPanel(

        h4("Original sample name file: "),
        helpText(" "),
        helpText("xlsx file should contain at one column - Name"),
        helpText("1. Name: put sample names in this column"),
        helpText("2. If in doubt, download the template and fill in"),
        
        br(),
       
        h4("Set QC samples: "),
        helpText(" "),
        helpText("Example: PO, 20; sol, 20; NIST, 10; CA, 10"),
        helpText("The type of QC sample and its corresponding number is specified and separated with ;"),

        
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
        
        h4("Complete / Block randomization: "),
        helpText(" "),
        helpText("Extra columns with randomizing factors need to be provided in the sample name file"),
        helpText("If subject is used as a randomizing factor, it should be provided in column 'Subject' in the uploaded sample name file"),
        helpText("The name for within subject factors* should start with 'withinS_' in the uploaded sample name file"),
        helpText("*within subject factors: if the same subject has samples covering different levels of the factor, then this is a within subject factor."),
        helpText("*Such as if the subject has samples at different time point, then time is a within subject factor and the column names should be withinS_time.")
      )
    )
  )
}
