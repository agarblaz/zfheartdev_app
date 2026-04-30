# Libraries
library(shiny)
library(ggplot2)
library(DT)
library(dplyr)
library(EnhancedVolcano)
library(plotly)
library(purrr)
library(ggvenn)
library(colorspace)
library(colourpicker)
library(shinydashboard)
library(shinyWidgets)
library(RColorBrewer)

# Activate garbage collector
gc()

# ---------- 1) LOAD (plain list) y PREPROCESS ----------
raw_tables <- list(
  LarvaevsEmbryo = readRDS("data/diffexp_LarvaevsEmbryo.rds"),
  AdultvsLarvae  = readRDS("data/diffexp_AdultvsLarvae.rds")
)

# Column normalization and name cleaning
preprocess_one <- function(data) {
  if (!is.data.frame(data))
    return(data)
  
  # Adapter for both DESeq2 and edgeR
  if ("log2FoldChange" %in% colnames(data) &&
      !"logFC" %in% colnames(data)) {
    data$logFC <- data$log2FoldChange
  }
  if ("padj" %in% colnames(data) && !"FDR" %in% colnames(data)) {
    data$FDR <- data$padj
  }
  if ("pvalue" %in% colnames(data) &&
      !"PValue" %in% colnames(data)) {
    data$PValue <- data$pvalue
  }
  
  # Filter duplicated and empty values
  if ("external_gene_name" %in% colnames(data)) {
    data <- data[!duplicated(data$external_gene_name) &
                   data$external_gene_name != "", , drop = FALSE]
  }
  
  for (col in c("logFC", "FDR", "PValue")) {
    if (col %in% colnames(data)) {
      data[[col]] <- suppressWarnings(as.numeric(as.character(data[[col]])))
    }
  }
  data <- data[order(abs(data$FDR), decreasing = FALSE), ]
  data$hover_text <- paste(
    "Gene:",
    rownames(data),
    "<br>",
    "Log2 Fold Change:",
    data$logFC,
    "<br>",
    "P-value:",
    data$FDR
  )
  
  data <- data[, !colnames(data) %in% c("entrezgene_id",
                                        "hsa_entrezgene_id",
                                        "mmu_gene",
                                        "mmu_entrezgene_id")]
  
  data <- data %>%
    mutate(
      external_gene_name = sprintf(
        '<a href="https://zfin.org/action/quicksearch/query?query=%s" target="_blank">%s</a>',
        external_gene_name,
        external_gene_name
      ),
      ensembl_gene_id = sprintf(
        '<a href="https://www.ensembl.org/Danio_rerio/Gene/Summary?g=%s" target="_blank">%s</a>',
        ensembl_gene_id,
        ensembl_gene_id
      ),
      hsa_gene = sprintf(
        '<a href="https://www.ensembl.org/Homo_sapiens/Gene/Summary?g=%s" target="_blank">%s</a>',
        hsa_gene,
        hsa_gene
      )
    )
  
  rownames(data) <- data$external_gene_name
  data
}

tables_list <- lapply(raw_tables, preprocess_one)

venndata <- list(
  "Larvae VS Embryo UP" = raw_tables[["LarvaevsEmbryo"]][which(
    raw_tables[["LarvaevsEmbryo"]]$FDR < 0.05 &
      raw_tables[["LarvaevsEmbryo"]]$logFC > 1.5), "external_gene_name"],
  "Larvae VS Embryo DOWN" = raw_tables[["LarvaevsEmbryo"]][which(
    raw_tables[["LarvaevsEmbryo"]]$FDR < 0.05 &
      raw_tables[["LarvaevsEmbryo"]]$logFC < -1.5), "external_gene_name"],
  "Adult VS Larvae UP" = raw_tables[["AdultvsLarvae"]][which(
    raw_tables[["AdultvsLarvae"]]$FDR < 0.05 &
      raw_tables[["AdultvsLarvae"]]$logFC > 1.5), "external_gene_name"],
  "Adult VS Larvae DOWN" = raw_tables[["AdultvsLarvae"]][which(
    raw_tables[["AdultvsLarvae"]]$FDR < 0.05 &
      raw_tables[["AdultvsLarvae"]]$logFC < -1.5), "external_gene_name"]
)
raw_tables <- reactiveVal(raw_tables)
tables <- reactiveVal(tables_list)
