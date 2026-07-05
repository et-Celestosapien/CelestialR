# ============================================================================
# Module: Expression Heatmap (ComplexHeatmap / pheatmap fallback)
# ============================================================================

heatmapUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Heatmap Settings", status = "primary", solidHeader = TRUE, width = 3,
        selectInput(ns("gene_source"), "Gene Selection:",
                    choices = c("Top variable" = "top_var", "Custom list" = "custom",
                                "From DE results" = "de")),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'top_var'", ns("gene_source")),
          numericInput(ns("top_n"), "Top N genes:", value = 50, min = 10, max = 500)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'custom'", ns("gene_source")),
          textAreaInput(ns("custom_genes"), "Gene list (one per line)", rows = 4)
        ),
        selectInput(ns("scale_method"), "Scaling:",
                    choices = c("Row z-score" = "row_zscore", "Log2(x+1)" = "log2", "None" = "none")),
        checkboxInput(ns("cluster_rows"), "Cluster rows", TRUE),
        checkboxInput(ns("cluster_cols"), "Cluster columns", TRUE),
        uiOutput(ns("split_col_ui")),
        hr(),
        actionButton(ns("run_heatmap"), "Generate Heatmap", class = "btn-success btn-block"),
        downloadButton(ns("dl_heatmap"), "Download PNG", class = "btn-info btn-block")
      ),
      column(9,
        box(title = "Expression Heatmap", status = "primary", width = 12,
            uiOutput(ns("heatmap_engine_note")),
            withSpinner(plotOutput(ns("heatmap_plot"), height = "650px"), type = 6, color = "#7c3aed"))
      )
    )
  )
}

heatmapServer <- function(id, genomic_store, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    selected_genes <- reactive({
      req(genomic_store$expr)
      expr <- genomic_store$expr
      src <- input$gene_source
      if (src == "top_var") {
        top_variable_genes(expr, input$top_n)
      } else if (src == "custom") {
        genes <- trimws(unlist(strsplit(input$custom_genes, "\n")))
        intersect(genes, rownames(expr))
      } else if (src == "de") {
        req(genomic_store$de_results)
        de <- genomic_store$de_results
        sig <- de[!is.na(de$padj) & de$padj < 0.05, ]
        head(sig$gene, input$top_n)
      } else {
        rownames(expr)[seq_len(min(50, nrow(expr)))]
      }
    })

    heatmap_data <- reactive({
      req(input$run_heatmap, genomic_store$expr)
      genes <- selected_genes()
      validate(need(length(genes) > 0, "No genes selected for heatmap."))
      mat <- genomic_store$expr[genes, , drop = FALSE]
      validate(need(nrow(mat) <= 500 && ncol(mat) <= 200,
                    "Matrix too large. Limit to 500 genes x 200 samples."))
      scale_expression(mat, input$scale_method)
    }) %>% bindEvent(input$run_heatmap)

    output$split_col_ui <- renderUI({
      req(genomic_store$clinical)
      selectInput(ns("split_col"), "Split columns by (optional):",
                  choices = c("None", names(genomic_store$clinical)))
    })

    output$heatmap_engine_note <- renderUI({
      engine <- if (pkg_available("ComplexHeatmap")) "ComplexHeatmap"
      else if (pkg_available("pheatmap")) "pheatmap (fallback)"
      else "No heatmap engine available"
      tags$small(class = "text-muted", "Rendering engine: ", tags$b(engine))
    })

    output$heatmap_plot <- renderPlot({
      req(heatmap_data())
      mat <- heatmap_data()
      ann_col <- NULL
      if (!is.null(genomic_store$clinical) && !is.null(genomic_store$sample_id_col) &&
          !is.null(input$split_col) && input$split_col != "None") {
        clin <- genomic_store$clinical
        sid <- genomic_store$sample_id_col
        idx <- match(colnames(mat), clin[[sid]])
        ann_col <- data.frame(
          Clinical = clin[[input$split_col]][idx],
          row.names = colnames(mat),
          stringsAsFactors = FALSE
        )
      }

      if (pkg_available("ComplexHeatmap")) {
        col_fun <- grDevices::colorRamp2(
          c(min(mat, na.rm = TRUE), 0, max(mat, na.rm = TRUE)),
          c("#3b82f6", "white", "#ef4444")
        )
        ht <- ComplexHeatmap::Heatmap(
          mat,
          name = "Expression",
          col = col_fun,
          cluster_rows = input$cluster_rows,
          cluster_columns = input$cluster_cols,
          top_annotation = if (!is.null(ann_col)) {
            ComplexHeatmap::HeatmapAnnotation(df = ann_col)
          } else NULL,
          show_row_names = nrow(mat) <= 60,
          show_column_names = ncol(mat) <= 40
        )
        ComplexHeatmap::draw(ht)
      } else if (pkg_available("pheatmap")) {
        pheatmap::pheatmap(
          mat,
          cluster_rows = input$cluster_rows,
          cluster_cols = input$cluster_cols,
          annotation_col = ann_col,
          color = grDevices::colorRampPalette(c("#3b82f6", "white", "#ef4444"))(100),
          show_rownames = nrow(mat) <= 60,
          show_colnames = ncol(mat) <= 40
        )
      } else {
        plot.new()
        text(0.5, 0.5, "Install ComplexHeatmap or pheatmap")
      }
    }, res = 120, height = 650)

    output$dl_heatmap <- downloadHandler(
      filename = function() "expression_heatmap.png",
      content = function(file) {
        req(heatmap_data())
        png(file, width = 1200, height = 900, res = 150)
        print(output$heatmap_plot)
        dev.off()
      }
    )
  })
}
