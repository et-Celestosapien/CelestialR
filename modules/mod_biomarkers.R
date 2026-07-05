# ============================================================================
# Module: Biomarkers (TMB, MSI proxy, GSVA signatures)
# ============================================================================

biomarkersUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Biomarker Settings", status = "primary", solidHeader = TRUE, width = 3,
        tabsetPanel(
          tabPanel("TMB",
            br(),
            numericInput(ns("tmb_cutoff"), "TMB-high cutoff (mut/Mb):", value = 10, min = 1),
            actionButton(ns("calc_tmb"), "Calculate TMB", class = "btn-success btn-block")
          ),
          tabPanel("MSI Proxy",
            br(),
            numericInput(ns("msi_cutoff"), "Indel burden cutoff:", value = 50, min = 1),
            actionButton(ns("calc_msi"), "Calculate MSI Proxy", class = "btn-success btn-block")
          ),
          tabPanel("Signatures",
            br(),
            textAreaInput(ns("signature_genes"), "Gene signature (one per line)", rows = 5,
                          placeholder = "CD8A\nPDCD1\nCTLA4"),
            actionButton(ns("calc_signature"), "Score Signature", class = "btn-success btn-block")
          )
        ),
        hr(),
        uiOutput(ns("survival_link_ui"))
      ),
      column(9,
        box(title = "TMB Distribution", status = "primary", width = 6,
            withSpinner(plotOutput(ns("tmb_plot"), height = "350px"), type = 6, color = "#7c3aed")),
        box(title = "MSI Proxy", status = "primary", width = 6,
            withSpinner(plotOutput(ns("msi_plot"), height = "350px"), type = 6, color = "#7c3aed")),
        box(title = "Signature Scores", status = "info", width = 12,
            DT::dataTableOutput(ns("signature_table")))
      )
    )
  )
}

biomarkersServer <- function(id, genomic_store, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    tmb_data <- reactive({
      req(input$calc_tmb, genomic_store$maf)
      validate(need(pkg_available("maftools"), "maftools required for TMB."))
      tmb <- maftools::tmb(maf = genomic_store$maf, captureSize = 50, logScale = FALSE)
      tmb$total_perMB <- tmb$total_perMB
      tmb$TMB_group <- ifelse(tmb$total_perMB >= input$tmb_cutoff, "TMB-High", "TMB-Low")
      genomic_store$tmb <- tmb
      tmb
    }) %>% bindEvent(input$calc_tmb)

    msi_data <- reactive({
      req(input$calc_msi)
      if (!is.null(genomic_store$maf) && pkg_available("maftools")) {
        maf_df <- genomic_store$maf_df
        if (is.null(maf_df)) maf_df <- genomic_store$maf@data
        indels <- maf_df[grepl("Del|Ins", maf_df$Variant_Classification), ]
        tmb <- as.data.frame(table(indels$Tumor_Sample_Barcode))
        names(tmb) <- c("Sample", "IndelCount")
      } else if (!is.null(genomic_store$maf_df)) {
        maf_df <- genomic_store$maf_df
        indels <- maf_df[grepl("Del|Ins", maf_df$Variant_Classification), ]
        tmb <- as.data.frame(table(indels$Tumor_Sample_Barcode))
        names(tmb) <- c("Sample", "IndelCount")
      } else {
        validate(need(FALSE, "Load MAF data for MSI proxy."))
      }
      tmb$MSI_status <- ifelse(tmb$IndelCount >= input$msi_cutoff, "MSI-High", "MSI-Low")
      genomic_store$msi <- tmb
      tmb
    }) %>% bindEvent(input$calc_msi)

    signature_scores <- reactive({
      req(input$calc_signature, genomic_store$expr)
      genes <- trimws(unlist(strsplit(input$signature_genes, "\n")))
      genes <- intersect(genes, rownames(genomic_store$expr))
      validate(need(length(genes) >= 2, "Need at least 2 genes in signature present in expression matrix."))
      mat <- genomic_store$expr[genes, , drop = FALSE]
      if (pkg_available("GSVA")) {
        scores <- GSVA::gsva(as.matrix(mat), gset.idx.list = list(Signature = genes), method = "gsva")
        as.data.frame(t(scores))
      } else {
        scores <- colMeans(mat, na.rm = TRUE)
        data.frame(Signature = scores, Sample = names(scores), row.names = names(scores))
      }
    }) %>% bindEvent(input$calc_signature)

    output$tmb_plot <- renderPlot({
      req(tmb_data())
      ggplot(tmb_data(), aes(x = total_perMB, fill = TMB_group)) +
        geom_histogram(bins = 30, alpha = 0.8) +
        geom_vline(xintercept = input$tmb_cutoff, linetype = "dashed", color = "red") +
        scale_fill_manual(values = c("TMB-High" = ONCODASH_COLORS$danger, "TMB-Low" = ONCODASH_COLORS$primary)) +
        labs(title = "Tumor Mutational Burden", x = "Mutations/Mb", y = "Count") +
        theme_oncodash(current_theme())
    })

    output$msi_plot <- renderPlot({
      req(msi_data())
      ggplot(msi_data(), aes(x = IndelCount, fill = MSI_status)) +
        geom_histogram(bins = 30, alpha = 0.8) +
        geom_vline(xintercept = input$msi_cutoff, linetype = "dashed", color = "red") +
        scale_fill_manual(values = c("MSI-High" = ONCODASH_COLORS$warning, "MSI-Low" = ONCODASH_COLORS$info)) +
        labs(title = "MSI Proxy (Indel Burden)", x = "Indel Count", y = "Samples") +
        theme_oncodash(current_theme())
    })

    output$signature_table <- DT::renderDataTable({
      req(signature_scores())
      DT::datatable(signature_scores(), options = list(pageLength = 15))
    })

    output$survival_link_ui <- renderUI({
      tagList(
        tags$p(tags$small("TMB/MSI groups are stored in genomic_store for downstream survival subgroup analysis.")),
        if (!is.null(genomic_store$tmb)) {
          tags$p(tags$b("TMB groups calculated."))
        }
      )
    })
  })
}
