# ============================================================================
# Module: Export (Batch Download)
# ============================================================================

exportUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Export Center", status = "primary", solidHeader = TRUE, width = 12,
        fluidRow(
          column(4,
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
          column(4,
            tags$div(
              style = "background: linear-gradient(135deg, #3b82f6, #1d4ed8); color:white; padding:20px; border-radius:8px; text-align:center;",
              icon("table", style = "font-size:40px; margin-bottom:10px;"),
              tags$h4("Table Export", style = "color:white; margin-top:5px;"),
              tags$p("Export analysis summary tables.", style = "color:#bfdbfe;"),
              hr(style = "border-color:rgba(255,255,255,0.2);"),
              tags$small("Use download buttons on individual analysis tabs.", style = "color:#93c5fd;")
            )
          ),
          column(4,
            tags$div(
              style = "background: linear-gradient(135deg, #10b981, #047857); color:white; padding:20px; border-radius:8px; text-align:center;",
              icon("image", style = "font-size:40px; margin-bottom:10px;"),
              tags$h4("Plot Export", style = "color:white; margin-top:5px;"),
              tags$p("Export publication-quality figures.", style = "color:#a7f3d0;"),
              hr(style = "border-color:rgba(255,255,255,0.2);"),
              tags$small("Use download buttons on individual plot tabs.", style = "color:#6ee7b7;")
            )
          )
        ),
        hr(),
        h4("Session Information"),
        tags$small("Useful for reproducibility when sharing results."),
        verbatimTextOutput(ns("session_info"))
      )
    )
  )
}

exportServer <- function(id, dataset) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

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

    output$session_info <- renderPrint({
      cat("OncoDash R Session Info\n")
      cat("======================\n\n")
      cat("Date:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
      cat("R Version:", R.version.string, "\n")
      cat("Platform:", .Platform$OS.type, "\n\n")
      cat("Loaded Packages:\n")
      pkgs <- sessionInfo()$otherPkgs
      if (!is.null(pkgs)) {
        for (p in names(pkgs)) {
          cat("  ", p, ":", pkgs[[p]]$Version, "\n")
        }
      }
    })
  })
}
