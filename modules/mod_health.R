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

healthServer <- function(id, health, pkg_version = NULL) {
  moduleServer(id, function(input, output, session) {
    touch_version <- function() {
      if (!is.null(pkg_version)) pkg_version()
    }

    pkg_table_df <- reactive({
      touch_version()
      core_pkgs <- CELESTIAL_PACKAGES$core
      tab_extra <- all_extra_packages(include_psm_extras = FALSE)
      psm_extra <- setdiff(all_extra_packages(include_psm_extras = TRUE), tab_extra)
      pkgs <- unique(c(core_pkgs, tab_extra, psm_extra))

      category <- vapply(pkgs, function(p) {
        if (p %in% core_pkgs) "Core"
        else if (p %in% tab_extra) "On-demand (tab)"
        else "On-demand (PSM method)"
      }, character(1L))

      used_by <- vapply(pkgs, function(p) {
        if (p %in% core_pkgs) return("Startup (core)")
        tabs <- names(CELESTIAL_TAB_PACKAGES)[vapply(
          CELESTIAL_TAB_PACKAGES, function(tp) p %in% tp, logical(1L)
        )]
        labels <- vapply(tabs, tab_label, character(1L))
        methods <- names(CELESTIAL_PSM_METHOD_PACKAGES)[vapply(
          CELESTIAL_PSM_METHOD_PACKAGES, function(mp) p %in% mp, logical(1L)
        )]
        if (length(methods) > 0L) {
          labels <- c(labels, paste0("PSM (", paste(methods, collapse = "/"), ")"))
        }
        paste(labels, collapse = ", ")
      }, character(1L))

      status <- vapply(pkgs, function(p) {
        if (!requireNamespace(p, quietly = TRUE)) {
          "Not installed"
        } else if (p %in% CELESTIAL_NAMESPACE_ONLY) {
          if (isNamespaceLoaded(p)) "Loaded (namespace)" else "Installed"
        } else if (paste0("package:", p) %in% search()) {
          "Loaded"
        } else {
          "Installed"
        }
      }, character(1L))

      data.frame(
        Package = pkgs,
        Category = category,
        Used_By = used_by,
        Status = status,
        stringsAsFactors = FALSE
      )
    })

    output$status_summary <- renderUI({
      df <- pkg_table_df()
      extra_df <- df[df$Category != "Core", , drop = FALSE]
      n_extra_total <- nrow(extra_df)
      n_extra_inst <- sum(extra_df$Status != "Not installed")

      tags$div(
        fluidRow(
          column(6, infoBox(
            "Core",
            ifelse(isTRUE(health$core_ok), "OK", "MISSING"),
            icon = icon("check-circle"),
            color = ifelse(isTRUE(health$core_ok), "green", "red"),
            width = 12
          )),
          column(6, infoBox(
            "On-Demand Packages",
            paste0(n_extra_inst, " / ", n_extra_total, " installed"),
            icon = icon("cubes"),
            color = ifelse(n_extra_inst == n_extra_total, "green", "purple"),
            width = 12
          ))
        )
      )
    })

    output$package_matrix <- DT::renderDataTable({
      df <- pkg_table_df()
      names(df)[names(df) == "Used_By"] <- "Used By"
      DT::datatable(df, options = list(pageLength = 15, dom = "tip"), rownames = FALSE) %>%
        DT::formatStyle(
          "Status",
          backgroundColor = DT::styleEqual(
            c("Loaded", "Loaded (namespace)", "Installed", "Not installed"),
            c("#d1fae5", "#d1fae5", "#dbeafe", "#fef3c7")
          )
        )
    })

    output$module_map <- renderUI({
      touch_version()
      tabs <- names(CELESTIAL_TAB_PACKAGES)
      items <- lapply(tabs, function(t) {
        st <- tab_packages_status(t)
        detail <- if (length(st$required) == 0L) {
          tags$span(style = "color:#10b981", "Ready (core only)")
        } else if (st$ready) {
          tags$span(style = "color:#10b981", "Ready")
        } else {
          tags$span(
            style = "color:#f59e0b",
            paste0("Installs on open: ", paste(st$missing, collapse = ", "))
          )
        }
        tags$li(tags$strong(tab_label(t)), " (", tags$code(t), ") — ", detail)
      })
      tags$ul(items)
    })

    output$install_cmds <- renderPrint({
      df <- pkg_table_df()
      missing <- df$Package[df$Status == "Not installed"]
      cmds <- install_commands_for(missing)
      if (length(cmds) == 0L) {
        cat("All core and on-demand packages are installed.\n")
      } else {
        cat(paste(cmds, collapse = "\n"), "\n")
      }
    })

    output$env_info <- renderPrint({
      cat("R:", health$r_version, "\n")
      cat("App root:", health$app_root, "\n")
      cat("Active library:", .libPaths()[1L], "\n")
      cat("Repository:", unname(celestial_cran_repos()[1L]), "\n")
      cat("renv lockfile:", health$renv_active, "\n")
      cat("CELESTIAL_ALLOW_INSTALL (startup core):", celestial_allow_install(), "\n")
      if (length(health$failed_modules) > 0L) {
        cat("Failed module sources:", paste(health$failed_modules, collapse = ", "), "\n")
      }
    })
  })
}
