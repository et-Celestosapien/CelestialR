# ============================================================================
# Module: Copy Number Variation (CNV)
# ============================================================================

cnvUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "CNV Settings", status = "primary", solidHeader = TRUE, width = 3,
        tags$p(tags$small("Import .seg files via Genomic Import, then visualize here.")),
        selectInput(ns("cnv_metric"), "Display:",
                    choices = c("Segment mean" = "seg.mean", "Log2 ratio" = "log2")),
        checkboxInput(ns("cnv_cluster"), "Cluster samples", TRUE),
        hr(),
        actionButton(ns("run_cnv"), "Generate CNV Heatmap", class = "btn-success btn-block"),
        downloadButton(ns("dl_cnv"), "Download PNG", class = "btn-default btn-block")
      ),
      column(9,
        box(title = "CNV Heatmap", status = "primary", width = 12,
            withSpinner(plotOutput(ns("cnv_plot"), height = "550px"), type = 6, color = "#7c3aed")),
        box(title = "CNV Summary", status = "info", width = 12,
            DT::dataTableOutput(ns("cnv_summary")))
      )
    )
  )
}

cnvServer <- function(id, genomic_store, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    cnv_matrix <- reactive({
      req(input$run_cnv, genomic_store$cnv)
      seg <- genomic_store$cnv
      validate(need(all(c("ID", "chrom", "loc.start", "loc.end", "num.mark", "seg.mean") %in% names(seg)),
                    "CNV segments must include ID, chrom, loc.start, loc.end, num.mark, seg.mean columns."))
      seg$region <- paste0(seg$chrom, ":", seg$loc.start, "-", seg$loc.end)
      mat <- tapply(seg$seg.mean, list(seg$region, seg$ID), mean, na.rm = TRUE)
      mat[is.na(mat)] <- 0
      mat
    }) %>% bindEvent(input$run_cnv)

    output$cnv_plot <- renderPlot({
      req(cnv_matrix())
      mat <- cnv_matrix()
      validate(need(nrow(mat) <= 500 && ncol(mat) <= 200, "CNV matrix too large for display."))

      if (pkg_available("ComplexHeatmap")) {
        col_fun <- grDevices::colorRamp2(c(-1, 0, 1), c("#3b82f6", "white", "#ef4444"))
        ht <- ComplexHeatmap::Heatmap(
          mat,
          name = "CNV",
          col = col_fun,
          cluster_rows = TRUE,
          cluster_columns = input$cnv_cluster,
          show_row_names = nrow(mat) <= 40,
          show_column_names = ncol(mat) <= 30
        )
        ComplexHeatmap::draw(ht)
      } else if (pkg_available("pheatmap")) {
        pheatmap::pheatmap(
          mat,
          cluster_cols = input$cnv_cluster,
          color = grDevices::colorRampPalette(c("#3b82f6", "white", "#ef4444"))(100),
          show_rownames = nrow(mat) <= 40,
          show_colnames = ncol(mat) <= 30
        )
      } else {
        plot.new()
        text(0.5, 0.5, "Install ComplexHeatmap or pheatmap for CNV heatmap")
      }
    }, res = 120, height = 550)

    output$cnv_summary <- DT::renderDataTable({
      req(genomic_store$cnv)
      seg <- genomic_store$cnv
      summary_df <- data.frame(
        Samples = length(unique(seg$ID)),
        Segments = nrow(seg),
        Chromosomes = length(unique(seg$chrom)),
        stringsAsFactors = FALSE
      )
      DT::datatable(summary_df)
    })

    output$dl_cnv <- downloadHandler(
      filename = function() "cnv_heatmap.png",
      content = function(file) {
        req(cnv_matrix())
        png(file, width = 1200, height = 800, res = 150)
        mat <- cnv_matrix()
        if (pkg_available("pheatmap")) {
          pheatmap::pheatmap(mat, silent = TRUE)
        }
        dev.off()
      }
    )
  })
}
