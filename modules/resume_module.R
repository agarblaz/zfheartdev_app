resumeUI <- function(id) {
  ns <- NS(id)
  fluidPage(
    fluidRow(
      column(
        12,
        DT::dataTableOutput(ns("resume_table")),
        textOutput(ns("errorMessage"))
        )
      )
    )
}

resumeServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    resume_data <- reactive({
      data <- tryCatch({
        read.csv(
          "data/studies.csv",
          sep = ";"
      )},
      error = function(e) {
        NULL
      })
      
      make_dataset_link <- function(id) {
        if (grepl("^GSE", id)) {
          sprintf('<a href="https://www.ncbi.nlm.nih.gov/geo/query/acc.cgi?acc=%s" target="_blank">%s</a>', id, id)
        } else if (grepl("^E-", id)) {
          sprintf('<a href="https://www.ebi.ac.uk/arrayexpress/experiments/%s" target="_blank">%s</a>', id, id)
        } else {
          id
        }
      }
  
      data <- data %>%
        mutate(
          Dataset = sapply(Dataset, make_dataset_link)
        )
    })
    
    resume_datatable <- reactive({
      data <- resume_data()
      
      DT::datatable(
        data,
        escape = FALSE,
        rownames = FALSE,
        options = list(
          columnDefs = list(
            list(className = "dt-center", targets = 0:9)
          )
        )
      )
    })
    
    output$resume_table <- DT::renderDataTable({
      resume_datatable()
    }, options = list(
      autoWidth = TRUE,
      scrollX = TRUE
    ), fillContainer = TRUE)
    
    output$errorMessage <- renderText({
      if (is.null(resume_data())) {
        "Error: Unable to load the data file."
      }
    })
  })
}