# ui -----------------------------
volcanoplotUI <- function(id) {
  ns <- NS(id)
  fluidPage(
    h2("Volcano Plot"),
    fluidRow(
      column(
        width = 12,
        # gene selector menu
        uiOutput(ns("gene_selector"))
      )),
      br(),
      # VOLCANO PLOT MAIN PANEL -----
      fluidRow(
        column(
          width = 12,
          # output ggplot volcano
          plotlyOutput(
            ns("volcano_plot"),
            width = "100%",
            height = "600px"
          ),
        
          br(),
          br(),
          
          # HIGHLIGHTED GENES TABLE -----
          dataTableOutput("gene_highlight_tbl")
        )
    )
    )
  }

# server -------------------------
volcanoplotServer <- function(id, comparison, tables) {
  moduleServer(id, function(input, output, session) {
    
    # REACTIVE DATA SELECTION BASED ON COMPARISON -----
    data <- reactive({
      req(comparison())
      tables()[[comparison()]]
    })
    
    # PRE-COMPUTE DATA WITH LOG PVAL -----
    data_with_logpval <- reactive({
      req(data())
      data() %>%
        mutate(
          log_pval = -log10(.data[["FDR"]]),
          expression = case_when(
            logFC >= 1.5 & FDR <= 0.05 ~ "Upregulated",
            logFC <= -1.5 & FDR <= 0.05 ~ "Downregulated",
            TRUE ~ "NS"
          ) %>% factor(levels = c("Upregulated", "Downregulated", "NS")),
          # Create hover text
          hover_text = paste0(
            "Gene: ", external_gene_name, "\n",
            "logFC: ", round(logFC, 3), "\n", 
            "FDR: ", format(FDR, scientific = TRUE, digits = 3)
          )
        )
    })
    
    # Get all available gene names (cached for performance)
    gene_choices <- reactive({
      req(data())
      sort(unique(data()[["external_gene_name"]]))
    }) %>% bindCache(comparison())
    
    # select genes to highlight - optimized version
    output$gene_selector <- renderUI({
      req(gene_choices())
      selectizeInput(
        session$ns("selected_genes"),
        "Select feature(s) to label",
        choices = gene_choices(),
        multiple = TRUE,
        selected = NULL,
        options = list(
          placeholder = 'Type to search for genes...',
          maxOptions = length(gene_choices()),
          create = FALSE
        )
      )
    })
    
    # PLOTLY VOLCANO PLOT - OPTIMIZED -----
    output$volcano_plot <- plotly::renderPlotly({
      req(data_with_logpval())
      
      plot_data <- data_with_logpval()
      highlight_genes <- input$selected_genes
      
      # Color mapping
      color_map <- c("Upregulated" = "red", "Downregulated" = "blue", "NS" = "grey")
      
      # Create a custom key for each point to fix click indexing
      plot_data <- plot_data %>%
        mutate(key = paste0("gene_", row_number()))
      
      # Create base plot with custom data source
      p <- plot_ly(source = "volcano") %>%
        layout(
          xaxis = list(title = "logFC"),
          yaxis = list(title = "-log10(FDR)"),
          showlegend = TRUE,
          hoverlabel = list(namelength = -1)
        )
      
      # Add all points in a single trace for correct click indexing
      p <- p %>% add_trace(
        data = plot_data,
        x = ~logFC,
        y = ~log_pval,
        type = 'scatter',
        mode = 'markers',
        key = ~key,
        customdata = ~external_gene_name,  # Store gene name for click events
        text = ~hover_text,
        hoverinfo = 'text',
        marker = list(
          color = ~ifelse(expression == "Upregulated", "red",
                          ifelse(expression == "Downregulated", "blue", "grey")),
          size = 6,
          opacity = 0.6
        ),
        name = "All genes",
        showlegend = FALSE
      )
      
      # Add highlighted genes as a separate trace
      if (!is.null(highlight_genes) && length(highlight_genes) > 0) {
        highlight_data <- plot_data[plot_data$external_gene_name %in% highlight_genes, ]
        
        if (nrow(highlight_data) > 0) {
          p <- p %>% add_trace(
            data = highlight_data,
            x = ~logFC,
            y = ~log_pval,
            type = 'scatter',
            mode = 'markers+text',
            text = ~external_gene_name,
            textposition = 'top center',
            textfont = list(color = 'black', size = 10),
            marker = list(
              color = 'black',
              size = 8,
              symbol = 'circle-open'
            ),
            name = 'Highlighted',
            hoverinfo = 'text',
            showlegend = FALSE
          )
        }
      }
      
      # Add threshold lines
      p <- p %>% 
        add_segments(
          x = 1.5, xend = 1.5, 
          y = 0, yend = max(plot_data$log_pval, na.rm = TRUE),
          line = list(dash = 'dash', color = 'grey', width = 1),
          showlegend = FALSE
        ) %>%
        add_segments(
          x = -1.5, xend = -1.5, 
          y = 0, yend = max(plot_data$log_pval, na.rm = TRUE),
          line = list(dash = 'dash', color = 'grey', width = 1),
          showlegend = FALSE
        ) %>%
        add_segments(
          x = min(plot_data$logFC, na.rm = TRUE), xend = max(plot_data$logFC, na.rm = TRUE),
          y = -log10(0.05), yend = -log10(0.05),
          line = list(dash = 'dash', color = 'grey', width = 1),
          showlegend = FALSE
        )
      
      # Add legend manually
      p <- p %>% add_trace(
        x = c(NA, NA, NA),
        y = c(NA, NA, NA),
        type = 'scatter',
        mode = 'markers',
        marker = list(
          color = c("red", "blue", "grey"),
          size = 8
        ),
        name = c("Upregulated", "Downregulated", "Not significant"),
        showlegend = TRUE
      )
      
      p
    })
    
    # CORRECTED CLICK EVENT HANDLER -----
    observeEvent(plotly::event_data("plotly_click", source = "volcano"), {
      click_data <- plotly::event_data("plotly_click", source = "volcano")
      req(click_data, data_with_logpval())
      
      # Get the custom data (gene name) from the click event
      clicked_gene <- click_data$customdata
      
      if (!is.null(clicked_gene) && length(clicked_gene) > 0) {
        current_genes <- input$selected_genes
        
        if (is.null(current_genes)) {
          updateSelectizeInput(session, "selected_genes", selected = clicked_gene)
        } else {
          if (clicked_gene %in% current_genes) {
            # Remove if already selected
            new_genes <- current_genes[current_genes != clicked_gene]
            updateSelectizeInput(session, "selected_genes", selected = new_genes)
          } else {
            # Add if not selected
            updateSelectizeInput(session, "selected_genes", 
                                 selected = c(current_genes, clicked_gene))
          }
        }
      }
    })
    
    # HIGHLIGHTED GENES TABLE -----
    highlight_gene_data <- reactive({
      req(data(), input$selected_genes)
      
      if (length(input$selected_genes) > 0) {
        data()[
          data()[["external_gene_name"]] %in% input$selected_genes, 
          c("external_gene_name", "logFC", "FDR"), 
          drop = FALSE]
      } else {
        data.frame(
          matrix(ncol = 3, nrow = 0,
                 dimnames = list(NULL, c("external_gene_name", "logFC", "FDR")))
        )
      }
    })
    
    output$gene_highlight_tbl <- renderDataTable({
      highlight_gene_data()
    })
  })
}