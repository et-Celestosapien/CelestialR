# ============================================================================
# Module: Genomic Data Import
# ============================================================================

genomicImportUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Genomic Import", status = "primary", solidHeader = TRUE, width = 4,
        tabsetPanel(
          tabPanel("MAF",
            br(),
            fileInput(ns("maf_file"), "MAF File", accept = c(".maf", ".txt", ".tsv", ".csv", ".gz")),
            actionButton(ns("load_maf"), "Load MAF", class = "btn-primary btn-block")
          ),
          tabPanel("Expression",
            br(),
            fileInput(ns("expr_file"), "Expression Matrix (genes x samples)",
                      accept = c(".csv", ".tsv", ".txt")),
            checkboxInput(ns("expr_is_counts"), "Raw counts (for DESeq2)", FALSE),
            actionButton(ns("load_expr"), "Load Expression", class = "btn-primary btn-block")
          ),
          tabPanel("Clinical",
            br(),
            fileInput(ns("clin_file"), "Clinical Annotations", accept = c(".csv", ".tsv", ".txt")),
            uiOutput(ns("sample_id_col_ui")),
            actionButton(ns("load_clin"), "Load Clinical", class = "btn-primary btn-block")
          ),
          tabPanel("CNV",
            br(),
            fileInput(ns("cnv_file"), "CNV Segments (.seg)", accept = c(".seg", ".txt", ".tsv", ".csv")),
            actionButton(ns("load_cnv"), "Load CNV", class = "btn-primary btn-block")
          ),
          tabPanel("GMT",
            br(),
            fileInput(ns("gmt_file"), "Gene Set (GMT)", accept = c(".gmt")),
            actionButton(ns("load_gmt"), "Load GMT", class = "btn-primary btn-block")
          )
        )
      ),
      column(8,
        box(title = "Genomic Data Summary", status = "info", width = 12,
            uiOutput(ns("genomic_summary"))),
        box(title = "Sample Alignment", status = "warning", width = 12, collapsible = TRUE,
            uiOutput(ns("alignment_status"))),
        box(title = "MAF Preview", status = "primary", width = 12, collapsible = TRUE, collapsed = TRUE,
            DT::dataTableOutput(ns("maf_preview")))
      )
    )
  )
}

genomicImportServer <- function(id, genomic_store) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$sample_id_col_ui <- renderUI({
      req(genomic_store$clinical)
      selectInput(ns("sample_id_col"), "Sample ID Column:",
                  choices = names(genomic_store$clinical))
    })

    observeEvent(input$load_maf, {
      req(input$maf_file)
      tryCatch({
        df <- read_maf_file(input$maf_file$datapath)
        v <- validate_maf_df(df)
        validate(need(v$ok, v$message))
        if (pkg_available("maftools")) {
          genomic_store$maf <- create_maf_object(df, genomic_store$clinical)
          genomic_store$maf_df <- df
        } else {
          genomic_store$maf <- NULL
          genomic_store$maf_df <- df
          showNotification("maftools not installed. MAF stored as data.frame only.", type = "warning")
        }
        showNotification(paste("Loaded MAF:", nrow(df), "variants"), type = "message")
      }, error = function(e) {
        showNotification(paste("MAF import failed:", e$message), type = "error")
      })
    })

    observeEvent(input$load_expr, {
      req(input$expr_file)
      tryCatch({
        mat <- read_expression_matrix(input$expr_file$datapath)
        genomic_store$expr <- mat
        genomic_store$expr_is_counts <- isTRUE(input$expr_is_counts)
        showNotification(paste("Loaded expression:", nrow(mat), "genes x", ncol(mat), "samples"),
                         type = "message")
      }, error = function(e) {
        showNotification(paste("Expression import failed:", e$message), type = "error")
      })
    })

    observeEvent(input$load_clin, {
      req(input$clin_file)
      tryCatch({
        ext <- tolower(tools::file_ext(input$clin_file$name))
        df <- if (ext == "csv") read.csv(input$clin_file$datapath, stringsAsFactors = FALSE)
        else read.delim(input$clin_file$datapath, stringsAsFactors = FALSE)
        genomic_store$clinical <- df
        showNotification(paste("Loaded clinical:", nrow(df), "samples"), type = "message")
      }, error = function(e) {
        showNotification(paste("Clinical import failed:", e$message), type = "error")
      })
    })

    observeEvent(input$sample_id_col, {
      genomic_store$sample_id_col <- input$sample_id_col
    })

    observeEvent(input$load_cnv, {
      req(input$cnv_file)
      tryCatch({
        df <- read.delim(input$cnv_file$datapath, stringsAsFactors = FALSE)
        genomic_store$cnv <- df
        showNotification(paste("Loaded CNV:", nrow(df), "segments"), type = "message")
      }, error = function(e) {
        showNotification(paste("CNV import failed:", e$message), type = "error")
      })
    })

    observeEvent(input$load_gmt, {
      req(input$gmt_file)
      tryCatch({
        genomic_store$gmt <- read_gmt_file(input$gmt_file$datapath)
        showNotification(paste("Loaded", length(genomic_store$gmt), "gene sets"), type = "message")
      }, error = function(e) {
        showNotification(paste("GMT import failed:", e$message), type = "error")
      })
    })

    output$genomic_summary <- renderUI({
      tagList(
        tags$p(tags$b("MAF:"), if (!is.null(genomic_store$maf) || !is.null(genomic_store$maf_df)) "Loaded" else "Not loaded"),
        tags$p(tags$b("Expression:"), if (!is.null(genomic_store$expr))
          paste(nrow(genomic_store$expr), "x", ncol(genomic_store$expr)) else "Not loaded"),
        tags$p(tags$b("Clinical:"), if (!is.null(genomic_store$clinical))
          paste(nrow(genomic_store$clinical), "rows") else "Not loaded"),
        tags$p(tags$b("CNV:"), if (!is.null(genomic_store$cnv))
          paste(nrow(genomic_store$cnv), "segments") else "Not loaded"),
        tags$p(tags$b("GMT:"), if (!is.null(genomic_store$gmt))
          paste(length(genomic_store$gmt), "sets") else "Not loaded")
      )
    })

    output$alignment_status <- renderUI({
      if (is.null(genomic_store$expr) || is.null(genomic_store$clinical)) {
        return(tags$p("Load expression and clinical data to check sample alignment."))
      }
      sid <- genomic_store$sample_id_col
      validate(need(!is.null(sid) && nzchar(sid), "Select sample ID column in Clinical tab."))
      al <- align_sample_ids(genomic_store$expr, genomic_store$clinical, sid)
      if (!al$ok) return(tags$p(style = "color:red;", al$message))
      interpretation_box(
        paste0(al$n_overlap, " overlapping samples (expr: ", al$n_expr, ", clinical: ", al$n_clin, ")."),
        type = "success"
      )
    })

    output$maf_preview <- DT::renderDataTable({
      req(genomic_store$maf_df)
      DT::datatable(head(genomic_store$maf_df, 100), options = list(scrollX = TRUE, pageLength = 10))
    })
  })
}
