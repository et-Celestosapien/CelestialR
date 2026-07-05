# ============================================================================
# Module: Oncoprint (maftools)
# ============================================================================

oncoprintUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Oncoprint Settings", status = "primary", solidHeader = TRUE, width = 3,
        numericInput(ns("top_genes"), "Top N Genes:", value = 20, min = 5, max = 100),
        selectInput(ns("sample_order"), "Sample Ordering:",
                    choices = c("Default" = "default", "By mutation burden" = "tmb")),
        uiOutput(ns("clinical_track_ui")),
        hr(),
        actionButton(ns("run_oncoprint"), "Generate Oncoprint", class = "btn-success btn-block"),
        downloadButton(ns("dl_oncoprint"), "Download PNG", class = "btn-info btn-block")
      ),
      column(9,
        box(title = "Oncoprint", status = "primary", width = 12,
            withSpinner(plotOutput(ns("oncoprint_plot"), height = "600px"), type = 6, color = "#7c3aed")),
        fluidRow(
          box(title = "Sample Summary", status = "info", width = 6,
              withSpinner(plotOutput(ns("maf_sample_summary"), height = "350px"), type = 6, color = "#7c3aed")),
          box(title = "Gene Summary", status = "info", width = 6,
              withSpinner(plotOutput(ns("maf_gene_summary"), height = "350px"), type = 6, color = "#7c3aed"))
        )
      )
    )
  )
}

oncoprintServer <- function(id, genomic_store, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    maf_obj <- reactive({
      genomic_store$maf
    })

    output$clinical_track_ui <- renderUI({
      req(genomic_store$clinical)
      selectInput(ns("clinical_track"), "Clinical Track (optional):",
                  choices = c("None", names(genomic_store$clinical)))
    })

    oncoplot_reactive <- reactive({
      req(input$run_oncoprint)
      validate(need(!is.null(maf_obj()), "Load MAF data in Genomic Import."))
      validate(need(pkg_available("maftools"), "maftools package required for oncoprint."))

      top <- input$top_genes
      clinical <- NULL
      if (!is.null(input$clinical_track) && input$clinical_track != "None" &&
          !is.null(genomic_store$clinical)) {
        clinical <- genomic_store$clinical
      }

      list(maf = maf_obj(), top = top, clinical = clinical, order = input$sample_order)
    }) %>% bindEvent(input$run_oncoprint)

    output$oncoprint_plot <- renderPlot({
      req(oncoplot_reactive())
      params <- oncoplot_reactive()
      maftools::oncoplot(
        maf = params$maf,
        top = params$top,
        clinicalData = params$clinical,
        removeNonMutated = TRUE
      )
    }, res = 120, height = 600)

    output$maf_sample_summary <- renderPlot({
      req(maf_obj(), pkg_available("maftools"))
      maftools::plotmafSummary(maf = maf_obj(), rmOutlier = TRUE, addStat = "median")
    }, res = 100, height = 350)

    output$maf_gene_summary <- renderPlot({
      req(maf_obj(), pkg_available("maftools"))
      gs <- maftools::getGeneSummary(maf_obj())
      if (nrow(gs) == 0) return(NULL)
      gs_top <- head(gs[order(-gs$MutatedSamples), ], 15)
      ggplot(gs_top, aes(x = reorder(Hugo_Symbol, MutatedSamples), y = MutatedSamples)) +
        geom_col(fill = ONCODASH_COLORS$primary) +
        coord_flip() + labs(x = NULL, y = "Mutated Samples", title = "Top Mutated Genes") +
        theme_oncodash(current_theme())
    }, res = 100, height = 350)

    output$dl_oncoprint <- downloadHandler(
      filename = function() "oncoprint.png",
      content = function(file) {
        req(oncoplot_reactive())
        params <- oncoplot_reactive()
        png(file, width = 1400, height = 900, res = 150)
        maftools::oncoplot(maf = params$maf, top = params$top, clinicalData = params$clinical)
        dev.off()
      }
    )
  })
}
