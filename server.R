source("modules/resume_module.R")
source("modules/datatable_module.R")
source("modules/volcanoplot_module.R")
source("modules/venn_module.R")
source("modules/gsea_module.R")
source("modules/cibersort_module.R")

server <- function(input, output, session) {
  resumeServer("resumetable")
  
  datatableServer(id = "datatable",
                  comparison = reactive(input$radio),
                  tables = tables)
  
  volcanoplotServer(id = "volcano",
                    comparison = reactive(input$radio),
                    tables = raw_tables)
  
  vennServer(id = "venn", venndata = reactiveVal(venndata))
  
  gseaServer("gsea",
             comparison = reactive(input$radio),
             ont = reactive(input$ont))
  
  cibersortServer("deconvolution")
}
