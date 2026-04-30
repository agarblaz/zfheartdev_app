source("modules/resume_module.R")
source("modules/datatable_module.R")
source("modules/volcanoplot_module.R")
source("modules/venn_module.R")
source("modules/gsea_module.R")
source("modules/cibersort_module.R")

dashboardPage(
  dashboardHeader(title = "Zebrafish Heart Development Transcriptome"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Home", tabName = "title"),
      menuItem("Data Selection", tabName = "resume"),
      menuItem("Differential Expression", tabName = "diffexp"),
      menuItem("Venn Diagram", tabName = "vennplot"),
      menuItem("Gene Set Enrichment", tabName = "gsea"),
      menuItem("Deconvolution", tabName = "deconvolution")
    )
  ),
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "title",
        includeMarkdown("./www/title.md")
        ),
    tabItem(tabName = "resume", wellPanel(fluidRow(
      column(12, resumeUI("resumetable"), textOutput("errorMessage"))
    ))),
    tabItem(
      tabName = "diffexp",
      fluidRow(
        # Adjust column width to align label
        column(
          12,
          radioGroupButtons(
            inputId = "radio",
            label = NULL,
            choices = list("Larvae vs Embryo" = "LarvaevsEmbryo",
                           "Adult vs Larvae" = "AdultvsLarvae"),
            selected = "LarvaevsEmbryo",
            justified = TRUE,
            status = "primary"
          )
        )
      ),
      fluidRow(column(
        12, datatableUI("datatable"), textOutput("errorMessage")
      )),
      fluidRow(column(
        12, volcanoplotUI("volcano"), textOutput("errorMessage")
      ))
    ),
    tabItem(tabName = "vennplot", wellPanel(fluidRow(
      column(12, vennUI("venn"), textOutput("errorMessage"))
    ))),
    tabItem(
      tabName = "gsea",
      fluidRow(
      # Adjust column width to align label
        column(
          12,
          radioGroupButtons(
            inputId = "radio",
            label = NULL,
            # Remove the default label here
            choices = list("Larvae vs Embryo" = "LarvaevsEmbryo",
                           "Adult vs Larvae" = "AdultvsLarvae"),
            selected = "LarvaevsEmbryo",
            justified = TRUE,
            status = "primary"
          )
        )
      ),
      fluidRow(column(
        12,
        radioGroupButtons(
          inputId = "ont",
          label = NULL,
          choices = list(
            "GO:BP" = "BP",
            "GO:CC" = "CC",
            "KEGG" = "KEGG"
          ),
          selected = "BP",
          justified = TRUE,
          status = "primary"
        )
      )),
      fluidRow(column(
        12, gseaUI("gsea"), textOutput("errorMessage")
      ))
    ),
    tabItem(tabName = "deconvolution", wellPanel(fluidRow(
      column(12, cibersortUI("deconvolution"), textOutput("errorMessage"))
    )))
  ))
)
