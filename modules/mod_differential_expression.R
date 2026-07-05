# ============================================================================
# Module: Differential Expression (DESeq2 / limma)
# ============================================================================

differentialExpressionUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "DE Settings", status = "primary", solidHeader = TRUE, width = 3,
        selectInput(ns("de_method"), "Method:",
                    choices = c("DESeq2 (counts)" = "deseq2", "limma (normalized)" = "limma")),
        uiOutput(ns("group_col_ui")),
        uiOutput(ns("group_a_ui")),
        uiOutput(ns("group_b_ui")),
        uiOutput(ns("batch_col_ui")),
        numericInput(ns("padj_cutoff"), "padj cutoff:", value = 0.05, min = 0.001, max = 0.2, step = 0.01),
        hr(),
        actionButton(ns("run_de"), "Run DE Analysis", class = "btn-success btn-block"),
        actionButton(ns("send_to_heatmap"), "Send to Heatmap", class = "btn-info btn-block"),
        downloadButton(ns("dl_de"), "Download Results", class = "btn-default btn-block")
      ),
      column(9,
        fluidRow(
          box(title = "Volcano Plot", status = "primary", width = 6,
              withSpinner(plotOutput(ns("volcano_plot"), height = "450px"), type = 6, color = "#7c3aed")),
          box(title = "MA Plot", status = "primary", width = 6,
              withSpinner(plotOutput(ns("ma_plot"), height = "450px"), type = 6, color = "#7c3aed"))
        ),
        box(title = "DE Results", status = "info", width = 12,
            DT::dataTableOutput(ns("de_table")))
      )
    )
  )
}

differentialExpressionServer <- function(id, genomic_store, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$group_col_ui <- renderUI({
      req(genomic_store$clinical)
      selectInput(ns("group_col"), "Group Column:",
                  choices = get_factor_cols(genomic_store$clinical))
    })
    output$group_a_ui <- renderUI({
      req(genomic_store$clinical, input$group_col)
      vals <- unique(genomic_store$clinical[[input$group_col]])
      selectInput(ns("group_a"), "Group A:", choices = vals)
    })
    output$group_b_ui <- renderUI({
      req(genomic_store$clinical, input$group_col)
      vals <- unique(genomic_store$clinical[[input$group_col]])
      selectInput(ns("group_b"), "Group B:", choices = vals)
    })
    output$batch_col_ui <- renderUI({
      req(genomic_store$clinical)
      selectInput(ns("batch_col"), "Batch Column (optional):",
                  choices = c("None", names(genomic_store$clinical)))
    })

    de_results <- reactive({
      req(input$run_de, genomic_store$expr, genomic_store$clinical,
          input$group_col, input$group_a, input$group_b)
      validate(need(!is.null(genomic_store$sample_id_col),
                    "Set sample ID column in Genomic Import."))

      expr <- genomic_store$expr
      clin <- genomic_store$clinical
      sid <- genomic_store$sample_id_col
      samples <- intersect(colnames(expr), clin[[sid]])
      validate(need(length(samples) >= 4, "Need at least 4 overlapping samples."))

      grp <- clin[[input$group_col]][match(samples, clin[[sid]])]
      keep <- grp %in% c(input$group_a, input$group_b)
      samples <- samples[keep]
      grp <- droplevels(factor(grp[keep]))

      mat <- expr[, samples, drop = FALSE]
      method <- input$de_method

      if (method == "deseq2") {
        validate(need(pkg_available("DESeq2"), "DESeq2 required for count-based DE."))
        validate(need(isTRUE(genomic_store$expr_is_counts),
                        "Mark expression as raw counts in Genomic Import for DESeq2."))
        coldata <- data.frame(group = grp, row.names = samples)
        dds <- DESeq2::DESeqDataSetFromMatrix(
          countData = round(mat), colData = coldata, design = ~ group
        )
        dds <- DESeq2::DESeq(dds, quiet = TRUE)
        res <- DESeq2::results(dds, contrast = c("group", input$group_a, input$group_b))
        df <- as.data.frame(res)
        df$gene <- rownames(df)
      } else {
        validate(need(pkg_available("limma"), "limma required for normalized DE."))
        design <- model.matrix(~ grp)
        fit <- limma::lmFit(mat, design)
        fit <- limma::eBayes(fit)
        tt <- limma::topTable(fit, coef = 2, number = Inf, sort.by = "none")
        df <- data.frame(
          gene = rownames(tt),
          log2FoldChange = tt$logFC,
          pvalue = tt$P.Value,
          padj = tt$adj.P.Val,
          baseMean = tt$AveExpr,
          stringsAsFactors = FALSE
        )
      }

      df <- df[!is.na(df$padj), ]
      genomic_store$de_results <- df
      df
    }) %>% bindEvent(input$run_de)

    observeEvent(input$send_to_heatmap, {
      req(de_results())
      showNotification("DE results sent to Heatmap module (select 'From DE results').", type = "message")
    })

    output$volcano_plot <- renderPlot({
      req(de_results())
      df <- de_results()
      df$sig <- df$padj < input$padj_cutoff & abs(df$log2FoldChange) > 1
      ggplot(df, aes(x = log2FoldChange, y = -log10(padj), color = sig)) +
        geom_point(alpha = 0.6, size = 1.5) +
        scale_color_manual(values = c("FALSE" = "grey70", "TRUE" = ONCODASH_COLORS$primary)) +
        geom_hline(yintercept = -log10(input$padj_cutoff), linetype = "dashed") +
        labs(title = "Volcano Plot", x = "log2 FC", y = "-log10 padj") +
        theme_oncodash(current_theme()) + theme(legend.position = "none")
    })

    output$ma_plot <- renderPlot({
      req(de_results())
      df <- de_results()
      if (!"baseMean" %in% names(df)) df$baseMean <- rowMeans(genomic_store$expr[df$gene, , drop = FALSE], na.rm = TRUE)
      ggplot(df, aes(x = log10(baseMean + 1), y = log2FoldChange)) +
        geom_point(alpha = 0.5, color = ONCODASH_COLORS$primary) +
        labs(title = "MA Plot", x = "log10 mean expression", y = "log2 FC") +
        theme_oncodash(current_theme())
    })

    output$de_table <- DT::renderDataTable({
      req(de_results())
      DT::datatable(de_results(), options = list(pageLength = 15, scrollX = TRUE))
    })

    output$dl_de <- downloadHandler(
      filename = function() "de_results.csv",
      content = function(file) write.csv(de_results(), file, row.names = FALSE)
    )
  })
}
