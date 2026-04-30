vennUI <- function(id) {
  ns <- NS(id)
  fluidPage(
    titlePanel("4-Set Venn Diagram of Gene Sets"),
    tabsetPanel(
      tabPanel("Venn Diagram",
               plotOutput(ns("vennplot"), height = "600px"),
               dataTableOutput(ns("geneTable"))
      ),
      tabPanel("Intersection Details",
               uiOutput(ns("intersectionDetails"))
      ),
      tabPanel("Summary Statistics",
               verbatimTextOutput(ns("summaryStats"))
      )
    )
  )
}

vennServer <- function(id, venndata) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Your gene sets data
    venndata_reactive <- reactive({
      vd <- NULL
      try({
        vd <- venndata()
      }, silent = TRUE)
      validate(
        need(
          is.list(vd) && length(vd) >= 2 && !is.null(names(vd)),
          "venndata must be a named list with at least 2 character vectors."
        )
      )
      vd <- lapply(vd, function(x) as.character(unique(x)))
      vd
    })
    
    # Venn diagram plot
    output$vennplot <- renderPlot({
      sets <- venndata_reactive()
      
      # Additional validation for plotting
      validate(
        need(length(sets) >= 2, "Need at least 2 sets to create a Venn diagram"),
        need(all(sapply(sets, length) > 0), "All sets must contain at least one element")
      )
      
      ggvenn(
        sets,
        fill_color = brewer.pal(4, "Accent"),
        show_percentage = FALSE,
        set_name_size = 0 ) +
        labs(title = "Gene Set Overlaps") +
        theme(
          legend.position = "right",
          plot.title = element_text(hjust = 0.5, size = 16, face = "bold"))
    })
    
    # Gene membership table
    output$geneTable <- renderDataTable({
      sets <- venndata_reactive()  # Fixed: was using venndata_reactive()
      
      all_genes <- unique(unlist(sets))
      
      # Create dynamic column names based on actual set names
      membership_data <- data.frame(Gene = all_genes)
      
      # Add columns for each set
      for(i in seq_along(sets)) {
        set_name <- names(sets)[i]
        if(is.null(set_name) || set_name == "") {
          set_name <- paste0("Set", i)
        }
        membership_data[[set_name]] <- all_genes %in% sets[[i]]
      }
      
      membership_data
    }, options = list(pageLength = 10))
    
    # Intersection details
    output$intersectionDetails <- renderUI({
      sets <- venndata_reactive()  # Fixed: was using gene_sets()
      
      # Get set names
      set_names <- names(sets)
      if(is.null(set_names)) {
        set_names <- paste0("Set", seq_along(sets))
      }
      
      # Calculate all intersections
      intersections <- list()
      
      # Single sets (only genes unique to that set)
      for(i in seq_along(sets)) {
        other_sets <- sets[-i]
        intersections[[paste0(set_names[i], " only")]] <- 
          setdiff(sets[[i]], Reduce(union, other_sets))
      }
      
      # Double intersections
      if(length(sets) >= 2) {
        for(i in 1:(length(sets)-1)) {
          for(j in (i+1):length(sets)) {
            intersections[[paste(set_names[i], "&", set_names[j])]] <- 
              intersect(sets[[i]], sets[[j]])
          }
        }
      }
      
      # Triple intersections (for 3+ sets)
      if(length(sets) >= 3) {
        for(i in 1:(length(sets)-2)) {
          for(j in (i+1):(length(sets)-1)) {
            for(k in (j+1):length(sets)) {
              intersections[[paste(set_names[i], set_names[j], set_names[k], sep = " & ")]] <- 
                Reduce(intersect, sets[c(i, j, k)])
            }
          }
        }
      }
      
      # All sets intersection (for 4 sets)
      if(length(sets) >= 4) {
        intersections[["All Sets"]] <- Reduce(intersect, sets)
      }
      
      # Create UI elements
      tagList(
        h3("Gene Intersections"),
        if(length(sets) == 0) {
          tags$p("No data available")
        } else {
          lapply(names(intersections), function(name) {
            genes <- intersections[[name]]
            tagList(
              h4(paste0(name, " (", length(genes), " genes)")),
              if(length(genes) > 0) {
                tags$div(
                  style = "background: #f5f5f5; padding: 10px; border-radius: 5px; margin-bottom: 15px;",
                  tags$p(paste(genes, collapse = ", "))
                )
              } else {
                tags$p("No genes", style = "color: #999;")
              },
              hr()
            )
          })
        }
      )
    })
    
    # Summary statistics
    output$summaryStats <- renderPrint({
      sets <- venndata_reactive()  # Fixed: was using gene_sets()
      
      if(length(sets) == 0) {
        cat("No data available\n")
        return()
      }
      
      set_names <- names(sets)
      if(is.null(set_names)) {
        set_names <- paste0("Set", seq_along(sets))
      }
      
      cat("SET SIZES:\n")
      for(i in seq_along(sets)) {
        cat(set_names[i], ":", length(sets[[i]]), "genes\n")
      }
      cat("\n")
      
      cat("OVERLAP COUNTS:\n")
      # Double overlaps
      if(length(sets) >= 2) {
        for(i in 1:(length(sets)-1)) {
          for(j in (i+1):length(sets)) {
            cat(set_names[i], "&", set_names[j], ":", 
                length(intersect(sets[[i]], sets[[j]])), "\n")
          }
        }
      }
      
      # Triple overlaps (for 3+ sets)
      if(length(sets) >= 3) {
        cat("\nTRIPLE OVERLAPS:\n")
        for(i in 1:(length(sets)-2)) {
          for(j in (i+1):(length(sets)-1)) {
            for(k in (j+1):length(sets)) {
              cat(set_names[i], "&", set_names[j], "&", set_names[k], ":", 
                  length(Reduce(intersect, sets[c(i, j, k)])), "\n")
            }
          }
        }
      }
      
      # All sets overlap (for 4 sets)
      if(length(sets) >= 4) {
        cat("\nALL SETS OVERLAP:\n")
        cat("All sets:", length(Reduce(intersect, sets)), "\n")
      }
      
      cat("\nTOTAL UNIQUE GENES:", length(unique(unlist(sets))), "\n")
    })
  })
}