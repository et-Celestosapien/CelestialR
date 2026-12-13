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
          column(6,
            tags$div(
              style = "background: linear-gradient(135deg, #7c3aed, #5b21b6); color:white; padding:20px; border-radius:8px; text-align:center;",
              icon("download", style = "font-size:40px; margin-bottom:10px;"),
              tags$h4("Data Export", style = "color:white; margin-top:5px;"),
              tags$p("Download the current working dataset.", style = "color:#ddd6fe;"),
              hr(style = "border-color:rgba(255,255,255,0.2);"),
              downloadButton(ns("export_sav"), "SPSS (.sav)", class = "btn-default btn-sm"),
              downloadButton(ns("export_csv"), "CSV", class = "btn-default btn-sm"),
              downloadButton(ns("export_xlsx"), "Excel", class = "btn-default btn-sm"),
              downloadButton(ns("export_rds"), "RDS", class = "btn-default btn-sm")
            )
          ),
          column(6,
            tags$div(
              style = "background: linear-gradient(135deg, #3b82f6, #1d4ed8); color:white; padding:20px; border-radius:8px; text-align:center;",
              icon("file-word", style = "font-size:40px; margin-bottom:10px;"),
              tags$h4("Report", style = "color:white; margin-top:5px;"),
              tags$p("Generate Word report stub.", style = "color:#bfdbfe;"),
              hr(style = "border-color:rgba(255,255,255,0.2);"),
              downloadButton(ns("export_report"), "Word Report", class = "btn-default btn-sm")
            )
          )
        ),
        hr(),
        h4("Session Information"),
        verbatimTextOutput(ns("session_info"))
      )
    )
  )
}

exportServer <- function(id, data_store, session_artifacts = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$export_sav <- downloadHandler(
      filename = function() paste0("celestial_data_", format(Sys.Date(), "%Y%m%d"), ".sav"),
      content = function(file) {
        df <- data_store()
        req(df)
        tryCatch({
          write_spss(df, file)
          showNotification("Data exported as SPSS (.sav).", type = "message")
        }, error = function(e) {
          showNotification(paste("Failed to export .sav:", conditionMessage(e)),
                           type = "error", duration = 8)
          stop(e)
        })
      }
    )

    output$export_csv <- downloadHandler(
      filename = function() paste0("celestial_data_", format(Sys.Date(), "%Y%m%d"), ".csv"),
      content = function(file) {
        df <- data_store()
        req(df)
        write.csv(as_analysis(df), file, row.names = FALSE)
        showNotification("Data exported as CSV.", type = "message")
      }
    )

    output$export_xlsx <- downloadHandler(
      filename = function() paste0("celestial_data_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        df <- data_store()
        req(df)
        export_df <- as_analysis(df)
        if (pkg_available("writexl")) {
          writexl::write_xlsx(export_df, file)
        } else {
          write.csv(export_df, gsub("\\.xlsx$", ".csv", file), row.names = FALSE)
          showNotification("writexl not available. Exported as CSV.", type = "warning")
        }
      }
    )

    output$export_rds <- downloadHandler(
      filename = function() paste0("celestial_data_", format(Sys.Date(), "%Y%m%d"), ".rds"),
      content = function(file) {
        df <- data_store()
        req(df)
        saveRDS(df, file)
        showNotification("Data exported as RDS.", type = "message")
      }
    )

    output$export_report <- downloadHandler(
      filename = function() paste0("celestial_report_", format(Sys.Date(), "%Y%m%d"), ".docx"),
      content = function(file) {
        if (!pkg_available("officer") || !pkg_available("flextable")) {
          writeLines(c(
            "Celestial R Report Stub",
            paste("Date:", Sys.time()),
            paste("R:", R.version.string),
            "Install officer and flextable for Word report generation."
          ), con = gsub("\\.docx$", ".txt", file))
          showNotification("officer/flextable not available. Exported text stub.", type = "warning")
          return(invisible(NULL))
        }
        doc <- officer::read_docx()
        doc <- officer::body_add_par(doc, "Celestial R Analysis Report", style = "heading 1")
        doc <- officer::body_add_par(doc, paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
        doc <- officer::body_add_par(doc, paste("R Version:", R.version.string))
        df <- data_store()
        if (!is.null(df)) {
          doc <- officer::body_add_par(doc, paste("Clinical dataset:", nrow(df), "rows x", ncol(df), "columns"))
          tbl_df <- head(as_analysis(df), 10)
          ft <- flextable::flextable(tbl_df)
          doc <- officer::body_add_flextable(doc, ft)
        }
        print(doc, target = file)
        showNotification("Word report generated.", type = "message")
      }
    )

    output$session_info <- renderPrint({
      cat("Celestial R Session Info\n")
      cat("======================\n\n")
      cat("Date:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
      cat("R Version:", R.version.string, "\n")
      cat("Platform:", .Platform$OS.type, "\n")
    })
  })
}
