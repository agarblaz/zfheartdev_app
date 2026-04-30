gseaUI <- function(id) {
  ns <- NS(id)
  fluidPage(column(12, DT::dataTableOutput(ns("gsea_table")), textOutput(ns("errorMessage"))))
}

gseaServer <- function(id, comparison, ont) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    gsea_reactive <- reactive({
      ontology_name <- ont()
      comparison_name <- comparison()
      gseadata <- tryCatch({
        readRDS(paste0(
          "data/gsea_",
          comparison_name,
          "_",
          ontology_name,
          ".rds"
        ))
      }, error = function(e) {
        NULL
      })
      
      # Extract result table
      gseadata <- gseadata@result
      if (ontology_name %in% c("BP", "CC")) {
        gseadata <- gseadata %>%
          mutate(
            ID = sprintf(
              '<a href="http://amigo.geneontology.org/amigo/term/%s" target="_blank">%s</a>',
              ID,
              ID
            )
          )
      } else {
        gseadata <- gseadata %>%
          mutate(
            ID = sprintf(
              '<a href="http://wwW.kegg.jp/pathway/%s" target="_blank">%s</a>',
              ID,
              ID
            )
          )
      }
      rownames(gseadata) <- gseadata$ID
      gseadata <- gseadata[, !colnames(gseadata) %in% c("ID")]
      gseadata
      
    })
    
    gseatable_reactive <- reactive({
      gseadata <- gsea_reactive()
      
      if (is.null(gseadata)) {
        return(NULL)
      } else {
        DT::datatable(
          gseadata,
          escape = FALSE,
          extensions = "Buttons",
          options = list(
            dom = "Bfrtip",
            buttons = c("copy", "csv", "excel", "pdf", "print"),
            autoWidth = TRUE,
            scrollX = TRUE,
            columnDefs = list(list(
              targets = "core_enrichment", visible = FALSE
            ))
          ),
          filter = "top",
          class = "display",
          width = "100%"
        ) %>%
          formatSignif(
            columns = c(
              "enrichmentScore",
              "NES",
              "pvalue",
              "p.adjust",
              "qvalue"
            ),
            digits = 3
          ) %>%
          formatStyle("pvalue",
                      fontWeight = styleInterval(0.05, c("bold", "normal")),
                      color = styleInterval(0.05, c("green", "black"))) %>%
          formatStyle("p.adjust",
                      fontWeight = styleInterval(0.05, c("bold", "normal")),
                      color = styleInterval(0.05, c("green", "black")))
      }
    })
    
    output$gsea_table <- DT::renderDataTable({
      gseatable_reactive()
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