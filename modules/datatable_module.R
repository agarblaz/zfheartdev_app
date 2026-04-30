datatableUI <- function(id) {
  ns <- NS(id)
  fluidPage(column(12, DT::dataTableOutput(ns("table")), textOutput(ns("errorMessage"))))
}

datatableServer <- function(id, comparison, tables) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    data_reactive <- reactive({
      all_tables <- tables()
      print(names(all_tables))
      comparison_name <- comparison()
      all_tables[[comparison_name]]
    })
    
    datatable_reactive <- reactive({
      data <- data_reactive()
      colnames(data)
      
      if (is.null(data)) {
        return(NULL)
      } else {
        DT::datatable(
          data,
          escape = FALSE,
          extensions = "Buttons",
          options = list(
            dom = "Bfrtip",
            buttons = c("copy", "csv", "excel", "pdf", "print"),
            autoWidth = TRUE,
            scrollX = TRUE,
            responsive = TRUE,
            initComplete = JS(
              "function(settings, json) {",
              "$(window).on('resize', function(){table.columns.adjust().draw();});",
              "}"
            ),
            columnDefs = list(
              list(targets = "hover_text", visible = FALSE),
              list(targets = "external_gene_name", visible = FALSE),
              list(className = "dt-center", targets = 0:8)
            )
          ),
          filter = "top",
          class = "display nowrap",
          width = "100%"
        ) %>%
          formatSignif(
            columns = c("logFC", "logCPM", "LR", "PValue", "FDR"),
            digits = 3
          ) %>%
          formatStyle("PValue",
                      fontWeight = styleInterval(0.05, c("bold", "normal")),
                      color = styleInterval(0.05, c("green", "black"))) %>%
          formatStyle("FDR",
                      fontWeight = styleInterval(0.05, c("bold", "normal")),
                      color = styleInterval(0.05, c("green", "black")))
      }
    })
    
    output$table <- DT::renderDataTable({
      datatable_reactive()
    }, options = list(
      autoWidth = TRUE,
      scrollX = TRUE
    ), fillContainer = TRUE)
    
    output$errorMessage <- renderText({
      if (is.null(data)) {
        "Error: Unable to load the data file."
      }
    })
  })
}
