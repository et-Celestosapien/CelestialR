# ============================================================================
# Module: System Status / Health
# ============================================================================

healthUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "System Status", status = "primary", solidHeader = TRUE, width = 12,
        uiOutput(ns("status_summary")),
        hr(),
        h4("Package Matrix"),
        withSpinner(DT::dataTableOutput(ns("package_matrix")), type = 6, color = "#7c3aed"),
        hr(),
        h4("Module Availability"),
        uiOutput(ns("module_map")),
        hr(),
        h4("Install Commands"),
        verbatimTextOutput(ns("install_cmds")),
        hr(),
        h4("Environment"),
        verbatimTextOutput(ns("env_info"))
      )
    )
  )
}

healthServer <- function(id, health) {
  moduleServer(id, function(input, output, session) {
    output$status_summary <- renderUI({
      h <- health
      tags$div(
        fluidRow(
          column(4, infoBox("Critical", ifelse(h$critical_ok, "OK", "MISSING"),
                            icon = icon("exclamation-circle"), color = ifelse(h$critical_ok, "green", "red"), width = 12)),
          column(4, infoBox("Clinical", ifelse(h$clinical_ok, "OK", "Partial"),
                            icon = icon("heartbeat"), color = ifelse(h$clinical_ok, "green", "yellow"), width = 12)),
          column(4, infoBox("Molecular", ifelse(h$molecular_ok, "OK", "Partial"),
                            icon = icon("dna"), color = ifelse(h$molecular_ok, "green", "yellow"), width = 12))
        )
      )
    })

    output$package_matrix <- DT::renderDataTable({
      pkgs <- unique(c(
        ONCODASH_PACKAGES$critical,
        ONCODASH_PACKAGES$clinical,
        ONCODASH_PACKAGES$molecular
      ))
      tier <- vapply(pkgs, function(p) {
        if (p %in% ONCODASH_PACKAGES$critical) "Critical"
        else if (p %in% ONCODASH_PACKAGES$clinical) "Clinical"
        else "Molecular"
      }, character(1))
      loaded <- pkgs %in% health$load_result$loaded
      df <- data.frame(
        Package = pkgs,
        Tier = tier,
        Status = ifelse(loaded, "Available", "Missing"),
        stringsAsFactors = FALSE
      )
      DT::datatable(df, options = list(pageLength = 15, dom = "tip"), rownames = FALSE) %>%
        DT::formatStyle("Status",
          backgroundColor = DT::styleEqual(c("Available", "Missing"), c("#d1fae5", "#fee2e2")))
    })

    output$module_map <- renderUI({
      tabs <- names(ONCODASH_TAB_REQUIREMENTS)
      items <- lapply(tabs, function(t) {
        ok <- tab_available(t, health$load_result)
        tags$li(tags$code(t), " — ",
                tags$span(style = paste0("color:", if (ok) "#10b981" else "#ef4444";),
                          if (ok) "Available" else "Unavailable"))
      })
      tags$ul(items)
    })

    output$install_cmds <- renderPrint({
      cmds <- health$install_commands
      if (length(cmds) == 0) cat("All packages available.\n")
      else cat(paste(cmds, collapse = "\n"), "\n")
    })

    output$env_info <- renderPrint({
      cat("R:", health$r_version, "\n")
      cat("App root:", health$app_root, "\n")
      cat("renv lockfile:", health$renv_active, "\n")
      cat("ONCODASH_ALLOW_INSTALL:", oncodash_allow_install(), "\n")
      if (length(health$failed_modules) > 0) {
        cat("Failed module sources:", paste(health$failed_modules, collapse = ", "), "\n")
      }
    })
  })
}
