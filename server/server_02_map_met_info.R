map_met_info_server <- function(id) {
  moduleServer(id, function(input, output, session) {

    output$download_met_map_example <- downloadHandler(
      filename = function() {
        paste("Example_02_00_met_mapping", "xlsx", sep = ".")
      },
      content = function(file) {
        file.copy("example_data/Example_02_00_met_mapping.xlsx", file)
      }
    )

    observeEvent(input$met_list_input, {
      req(input$met_list_input$datapath)
      df <- tryCatch(readxl::read_excel(input$met_list_input$datapath), error = function(e) NULL)
      if (is.null(df)) return(NULL)
      vals$met_input <- df
      cols <- names(df)
      updateSelectInput(session, "met_name_col", choices = cols, selected = cols[1])
    })

    observeEvent(input$map_met_info, {
      withBusyIndicatorServer(session$ns("map_met_info"), {
        req(vals$met_input)
        name_col <- input$met_name_col
        if (is.null(name_col) || !nzchar(name_col)) name_col <- names(vals$met_input)[1]
        mapped <- tryCatch(
          map_metabolite_info(
            input_file = vals$met_input,
            name_col = name_col,
            path_output = NULL
          ),
          error = function(e) {
            msg <- conditionMessage(e)
            calls <- paste(capture.output(traceback()), collapse = "\n")
            message("map_metabolite_info error: ", msg, "\n", calls)
            showNotification(paste("Mapping failed:", msg), type = "error", duration = NULL)
            return(NULL)
          }
        )
        req(!is.null(mapped))
        vals$met_mapped <- mapped
      })
    })

    output$met_map_table <- renderDataTable({
      req(vals$met_mapped)
      datatable(vals$met_mapped)
    })

    output$download_mapped_met <- downloadHandler(
      filename = function() {
        paste0("mapped_metabolites_", Sys.Date(), ".xlsx")
      },
      content = function(file) {
        req(vals$met_mapped)
        openxlsx::write.xlsx(vals$met_mapped, file)
      }
    )

  })
}
