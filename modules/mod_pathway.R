# ============================================================================
# Module: Pathway / GSEA Analysis
# ============================================================================

pathwayUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Pathway Settings", status = "primary", solidHeader = TRUE, width = 3,
        selectInput(ns("pathway_method"), "Method:",
                    choices = c("Over-representation (ORA)" = "ora",
                                "GSEA (ranked list)" = "gsea")),
        selectInput(ns("pathway_collection"), "Gene Set Collection:",
                    choices = c("Hallmark" = "H", "KEGG" = "C2", "Reactome" = "C2", "Custom GMT" = "custom")),
        numericInput(ns("padj_cutoff"), "padj cutoff:", value = 0.05, min = 0.001, max = 0.2, step = 0.01),
        hr(),
        actionButton(ns("run_pathway"), "Run Pathway Analysis", class = "btn-success btn-block"),
        downloadButton(ns("dl_pathway"), "Download Results", class = "btn-default btn-block")
      ),
      column(9,
        box(title = "Enrichment Results", status = "primary", width = 12,
            DT::dataTableOutput(ns("pathway_table"))),
        box(title = "Dot Plot", status = "info", width = 12,
            withSpinner(plotOutput(ns("pathway_dot"), height = "450px"), type = 6, color = "#7c3aed"))
      )
    )
  )
}

pathwayServer <- function(id, genomic_store, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    gene_sets <- reactive({
      if (input$pathway_collection == "custom") {
        req(genomic_store$gmt)
        return(genomic_store$gmt)
      }
      if (!pkg_available("msigdbr")) return(NULL)
      msig_fn <- function(collection) {
        tryCatch(
          msigdbr::msigdbr(species = "Homo sapiens", collection = collection),
          error = function(e) msigdbr::msigdbr(species = "Homo sapiens", category = collection)
        )
      }
      msig <- msig_fn(if (input$pathway_collection == "H") "H" else "C2")
      split(msig$gene_symbol, msig$gs_name) %>% lapply(unique)
    })

    pathway_results <- reactive({
      req(input$run_pathway, genomic_store$de_results)
      de <- genomic_store$de_results
      validate(need(nrow(de) > 0, "Run differential expression first."))

      if (input$pathway_method == "ora") {
        validate(need(pkg_available("clusterProfiler"), "clusterProfiler required for ORA."))
        genes <- de$gene[!is.na(de$padj) & de$padj < input$padj_cutoff & de$log2FoldChange > 0]
        validate(need(length(genes) >= 5, "Need at least 5 upregulated genes."))
        if (input$pathway_collection == "custom") {
          gs <- gene_sets()
          res <- clusterProfiler::enricher(gene = genes, TERM2GENE = data.frame(
            term = rep(names(gs), vapply(gs, length, integer(1))),
            gene = unlist(gs)
          ))
        } else {
          res <- clusterProfiler::enricher(
            gene = genes,
            TERM2GENE = msigdbr::msigdbr(species = "Homo sapiens", category = "H")[, c("gs_name", "gene_symbol")]
          )
        }
        as.data.frame(res)
      } else {
        validate(need(pkg_available("fgsea"), "fgsea required for GSEA."))
        gs <- gene_sets()
        validate(need(!is.null(gs), "Gene sets unavailable."))
        ranks <- de$log2FoldChange
        names(ranks) <- de$gene
        ranks <- sort(ranks[!is.na(ranks)], decreasing = TRUE)
        fgsea::fgsea(pathways = gs, stats = ranks, nperm = 1000) %>% as.data.frame()
      }
    }) %>% bindEvent(input$run_pathway)

    output$pathway_table <- DT::renderDataTable({
      req(pathway_results())
      DT::datatable(pathway_results(), options = list(pageLength = 15, scrollX = TRUE))
    })

    output$pathway_dot <- renderPlot({
      req(pathway_results())
      df <- head(pathway_results()[order(pathway_results()$p.adjust), ], 20)
      term_col <- if ("Description" %in% names(df)) "Description" else if ("pathway" %in% names(df)) "pathway" else names(df)[1]
      count_col <- if ("Count" %in% names(df)) "Count" else if ("size" %in% names(df)) "size" else NULL
      p_col <- if ("p.adjust" %in% names(df)) "p.adjust" else "padj"
      if (is.null(count_col)) df$Count <- 10
      else df$Count <- df[[count_col]]
      ggplot(df, aes(x = Count, y = reorder(.data[[term_col]], Count), color = .data[[p_col]])) +
        geom_point(size = 4) +
        scale_color_gradient(low = ONCODASH_COLORS$danger, high = ONCODASH_COLORS$primary) +
        labs(title = "Pathway Enrichment", x = "Gene Count", y = NULL) +
        theme_oncodash(current_theme())
    })

    output$dl_pathway <- downloadHandler(
      filename = function() "pathway_results.csv",
      content = function(file) write.csv(pathway_results(), file, row.names = FALSE)
    )
  })
}
