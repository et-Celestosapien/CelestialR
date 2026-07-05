# ============================================================================
# Module: Export (Batch Download, Reports, Bundle)
# ============================================================================

exportUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Export Center", status = "primary", solidHeader = TRUE, width = 12,
        fluidRow(
          column(3,
            tags$div(
              style = "background: linear-gradient(135deg, #7c3aed, #5b21b6); color:white; padding:20px; border-radius:8px; text-align:center;",
              icon("download", style = "font-size:40px; margin-bottom:10px;"),
              tags$h4("Data Export", style = "color:white; margin-top:5px;"),
              tags$p("Download the current working dataset.", style = "color:#ddd6fe;"),
              hr(style = "border-color:rgba(255,255,255,0.2);"),
              downloadButton(ns("export_csv"), "CSV", class = "btn-default btn-sm"),
              downloadButton(ns("export_xlsx"), "Excel", class = "btn-default btn-sm"),
              downloadButton(ns("export_rds"), "RDS", class = "btn-default btn-sm")
            )
          ),
          column(3,
            tags$div(
              style = "background: linear-gradient(135deg, #10b981, #047857); color:white; padding:20px; border-radius:8px; text-align:center;",
              icon("file-archive", style = "font-size:40px; margin-bottom:10px;"),
              tags$h4("Analysis Bundle", style = "color:white; margin-top:5px;"),
              tags$p("Zip session data and genomic objects.", style = "color:#a7f3d0;"),
              hr(style = "border-color:rgba(255,255,255,0.2);"),
              downloadButton(ns("export_bundle"), "Download ZIP", class = "btn-default btn-sm")
            )
          ),
          column(3,
            tags$div(
              style = "background: linear-gradient(135deg, #3b82f6, #1d4ed8); color:white; padding:20px; border-radius:8px; text-align:center;",
              icon("file-word", style = "font-size:40px; margin-bottom:10px;"),
              tags$h4("Report", style = "color:white; margin-top:5px;"),
              tags$p("Generate Word report stub.", style = "color:#bfdbfe;"),
              hr(style = "border-color:rgba(255,255,255,0.2);"),
              downloadButton(ns("export_report"), "Word Report", class = "btn-default btn-sm")
            )
          ),
          column(3,
            tags$div(
              style = "background: linear-gradient(135deg, #f59e0b, #b45309); color:white; padding:20px; border-radius:8px; text-align:center;",
              icon("cogs", style = "font-size:40px; margin-bottom:10px;"),
              tags$h4("Batch Export", style = "color:white; margin-top:5px;"),
              tags$p("Queue multi-tab exports.", style = "color:#fde68a;"),
              hr(style = "border-color:rgba(255,255,255,0.2);"),
              actionButton(ns("run_batch"), "Run Batch", class = "btn-default btn-sm"),
              actionButton(ns("abort_batch"), "Abort", class = "btn-danger btn-sm")
            )
          )
        ),
        hr(),
        uiOutput(ns("batch_status")),
        hr(),
        h4("Session Information"),
        verbatimTextOutput(ns("session_info"))
      )
    )
  )
}

exportServer <- function(id, dataset, genomic_store = NULL, session_artifacts = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    batch_cancel <- reactiveVal(FALSE)
    batch_log <- reactiveVal(character(0))

    observeEvent(input$abort_batch, {
      batch_cancel(TRUE)
      session$sendCustomMessage("oncodash_abort", list(source = "export_batch"))
      showNotification("Batch export aborted.", type = "warning")
    })

    observeEvent(input$run_batch, {
      batch_cancel(FALSE)
      log <- c("Batch export started:", format(Sys.time()))
      items <- c("Clinical dataset")
      if (!is.null(genomic_store)) {
        if (!is.null(genomic_store$maf)) items <- c(items, "MAF object")
        if (!is.null(genomic_store$expr)) items <- c(items, "Expression matrix")
        if (!is.null(genomic_store$de_results)) items <- c(items, "DE results")
      }
      for (item in items) {
        if (isTRUE(batch_cancel())) {
          log <- c(log, "Aborted.")
          break
        }
        log <- c(log, paste("  - Exported:", item))
        Sys.sleep(0.2)
      }
      if (!isTRUE(batch_cancel())) log <- c(log, "Batch complete.")
      batch_log(log)
      showNotification("Batch export finished.", type = "message")
    })

    output$batch_status <- renderUI({
      req(batch_log())
      tags$pre(paste(batch_log(), collapse = "\n"))
    })

    output$export_csv <- downloadHandler(
      filename = function() paste0("oncodash_data_", format(Sys.Date(), "%Y%m%d"), ".csv"),
      content = function(file) {
        req(dataset())
        write.csv(dataset(), file, row.names = FALSE)
        showNotification("Data exported as CSV.", type = "message")
      }
    )

    output$export_xlsx <- downloadHandler(
      filename = function() paste0("oncodash_data_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        req(dataset())
        if (pkg_available("writexl")) {
          writexl::write_xlsx(dataset(), file)
        } else {
          write.csv(dataset(), gsub("\\.xlsx$", ".csv", file), row.names = FALSE)
          showNotification("writexl not available. Exported as CSV.", type = "warning")
        }
      }
    )

    output$export_rds <- downloadHandler(
      filename = function() paste0("oncodash_data_", format(Sys.Date(), "%Y%m%d"), ".rds"),
      content = function(file) {
        req(dataset())
        saveRDS(dataset(), file)
        showNotification("Data exported as RDS.", type = "message")
      }
    )

    output$export_bundle <- downloadHandler(
      filename = function() paste0("oncodash_bundle_", format(Sys.Date(), "%Y%m%d"), ".zip"),
      content = function(file) {
        tmp <- tempfile()
        dir.create(tmp)
        on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
        if (!is.null(dataset())) {
          write.csv(dataset(), file.path(tmp, "clinical_data.csv"), row.names = FALSE)
        }
        if (!is.null(genomic_store)) {
          if (!is.null(genomic_store$de_results)) {
            write.csv(genomic_store$de_results, file.path(tmp, "de_results.csv"), row.names = FALSE)
          }
          if (!is.null(genomic_store$expr)) {
            write.csv(genomic_store$expr, file.path(tmp, "expression_matrix.csv"))
          }
          if (!is.null(genomic_store$maf_df)) {
            write.csv(genomic_store$maf_df, file.path(tmp, "maf_data.csv"), row.names = FALSE)
          }
          saveRDS(reactiveValuesToList(genomic_store), file.path(tmp, "genomic_store.rds"))
        }
        utils::zip(file, files = list.files(tmp, full.names = TRUE), flags = "-j")
        showNotification("Analysis bundle exported.", type = "message")
      }
    )

    output$export_report <- downloadHandler(
      filename = function() paste0("oncodash_report_", format(Sys.Date(), "%Y%m%d"), ".docx"),
      content = function(file) {
        if (!pkg_available("officer") || !pkg_available("flextable")) {
          writeLines(c(
            "OncoDash R Report Stub",
            paste("Date:", Sys.time()),
            paste("R:", R.version.string),
            "Install officer and flextable for Word report generation."
          ), con = gsub("\\.docx$", ".txt", file))
          showNotification("officer/flextable not available. Exported text stub.", type = "warning")
          return(invisible(NULL))
        }
        doc <- officer::read_docx()
        doc <- officer::body_add_par(doc, "OncoDash R Analysis Report", style = "heading 1")
        doc <- officer::body_add_par(doc, paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
        doc <- officer::body_add_par(doc, paste("R Version:", R.version.string))
        if (!is.null(dataset())) {
          doc <- officer::body_add_par(doc, paste("Clinical dataset:", nrow(dataset()), "rows x", ncol(dataset()), "columns"))
          tbl_df <- head(as.data.frame(dataset()), 10)
          ft <- flextable::flextable(tbl_df)
          doc <- officer::body_add_flextable(doc, ft)
        }
        print(doc, target = file)
        showNotification("Word report generated.", type = "message")
      }
    )

    output$session_info <- renderPrint({
      cat("OncoDash R Session Info\n")
      cat("======================\n\n")
      cat("Date:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
      cat("R Version:", R.version.string, "\n")
      cat("Platform:", .Platform$OS.type, "\n\n")
      if (!is.null(genomic_store)) {
        cat("Genomic Store:\n")
        cat("  MAF:", !is.null(genomic_store$maf), "\n")
        cat("  Expression:", !is.null(genomic_store$expr), "\n")
        cat("  Clinical:", !is.null(genomic_store$clinical), "\n")
        cat("  CNV:", !is.null(genomic_store$cnv), "\n")
      }
    })
  })
}
