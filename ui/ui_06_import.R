tabPanel("Upload",
  sidebarLayout(
    sidebarPanel(
      tags$span(style="color:#72bcd4", "Upload data files"),
      
      br(),
      br(),    
      
      downloadButton("download_preprocess_example", "Download example"),
      
      br(),
      br(),
      
      radioButtons("uploadChoice", "",
                  c("Data files" = "data.files",
                    "Example data" = "example"
                  ), selected = "data.files"),
  
      conditionalPanel(condition = sprintf("input['%s'] == 'example'", "uploadChoice"),
                       selectInput("example_data", "Example dataset",
                                   c(
                                     "Simulated dataset" = "toy"
                                    )),
                       withBusyIndicatorUI(
                           actionButton("upload_example",
                                        "Upload",
                                        class = "btn-primary")
                       )
      ),
  
      conditionalPanel(condition = sprintf("input['%s'] == 'data.files'", "uploadChoice"),
                       fileInput("peaks", "Peaks file (required):",
                           accept = c(
                                      "xlsx",
                                      "text/csv",
                                      "text/comma-separated-values",
                                      "text/tab-separated-values",
                                      "text/plain",
                                      ".csv",
                                      ".tsv"
                                      
                                    )
                       ),
                       # fileInput("istd", "Internal standard file (optional):",
                       #     accept = c(
                       #                "xlsx",
                       #                "text/csv",
                       #                "text/comma-separated-values",
                       #                "text/tab-separated-values",
                       #                "text/plain",
                       #                ".csv",
                       #                ".tsv"
                       #              )
                       # ),
                       fileInput("design", "Study design file (optional):",
                           accept = c(
                                      "xlsx",
                                      "text/csv",
                                      "text/comma-separated-values",
                                      "text/tab-separated-values",
                                      "text/plain",
                                      ".csv",
                                      ".tsv"
                                    )
                       ),
  
                       #Input: Checkbox if file has informative sample name
                       checkboxInput("standard.name", "Standard sample name", FALSE),

                       radioButtons("sample.pattern", "Sample pattern",
                                    choices = c(".mzML Peak area" = ".mzML Peak area",
                                                #.mzML = ".mzML",
                                                None = "none"
                                    ),
                                    selected = "none"),
                       
                       # Input: Select separator ----
                       radioButtons("sep.datafiles", "Separator",
                                    choices = c(Tab = "\t",
                                                Comma = ",",
                                                Semicolon = ";"
                                    ),
                                    selected = ";"),
                       withBusyIndicatorUI(
                         actionButton("upload_DataFiles",
                                      "Upload",
                                      class = "btn-primary")
                       )
      ),
    ),
   
    mainPanel(
      conditionalPanel(condition = "input.uploadChoice === 'example'",
        conditionalPanel(condition = "input.example_data == 'toy'",
                         h4("Example dataset"),
                         h5("")
                  
                        )
  
      ),
      
      conditionalPanel(condition = "input.uploadChoice === 'data.files'",

                       helpText("Peaks files: "),
                       helpText("csv or xlsx files exported from preprocessing software such as MZMine 2"),
                       helpText("1. The column name for retention time, m/z and identity should be the following"),
                       helpText("   'rt', 'mz', 'Identity'"),
                       helpText("2. Samples should start from the 8th column"),
                       br(),
                       
                       helpText("Internal standard file: "),
                       helpText("csv or xlsx files exported from preprocessing software such as MZMine 2"),
                       helpText("1. The column name for retention time, m/z and identity should be the following"),
                       helpText("   'rt', 'mz', 'Identity'"),
                       helpText("2. Samples should start from the 8th column"),
                       br(),
                       
                       helpText("Study design file (optional): "),
                       tags$img(src='study_design.png', height = 169, width = 449),
                       br(),
                       helpText("csv or xlsx files containing information about samples"),
                       helpText("1. The column name for sample name should be 'Sample.name'"),
                       helpText("2. If sample names are not informative, column 'Sample.type' and 'Batch'"),
                       helpText("should be included to indicate the sample type and batch information ")

      )
    )
  )
)
