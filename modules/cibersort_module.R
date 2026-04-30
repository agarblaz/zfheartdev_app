# CIBERSORT Module UI
# This module plots an interactive barplot with the result from CIBERSORTx

cibersortUI <- function(id) {
  ns <- NS(id)

  fluidPage(
    fluidRow(
      column(
        12,
        plotly::plotlyOutput(ns("cibersort_barplot")),
        textOutput(ns("errorMessage"))
      )
    )
  )
}

cibersortServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    celldata_reactive <- reactive({
      celldata <- tryCatch({
        read.csv(
          "data/deconvolution.csv",
          header = TRUE,
          row.names = 1
        )
      }, error = function(e) {
        NULL
      })
      
      celldata <- celldata[, !colnames(celldata) %in% c(
        "P-value", "RMSE", "Correlation", "P.value")]
      celldata <- celldata[, !colnames(celldata) %in% names(
        which((colSums(celldata[,-1]) == 0) == TRUE)
      )]
    })

    barplot_reactive <- reactive({
      celldata <- celldata_reactive()

      if (is.null(celldata)) {
        return(NULL)
      } else {
        celldata_long <- reshape2::melt(as.matrix(celldata))
        colnames(celldata_long) <- c("Age", "CellType", "Proportion")

        p <- plotly::plot_ly(
          data = celldata_long,
          x = ~Proportion,
          y = ~Age,
          color = ~CellType,
          type = "bar",
          orientation = "h"
        ) %>%
          plotly::layout(
            barmode = "stack",
            xaxis = list(title = "Proportion"),
            yaxis = list(title = "Age")
          )
        
        p
      }
    })

    output$cibersort_barplot <- plotly::renderPlotly({
      barplot_reactive()
    })

    output$errorMessage <- renderText({
      if (is.null(celldata_reactive())) {
        "CIBERSORTx data not found. Please ensure the file 'deconvolution.csv' is in the 'data' directory."
      }
    })
  })
}