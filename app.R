# ============================================================================
# Celestial R — Oncology Research Analysis Suite
# ============================================================================

if (requireNamespace("shiny", quietly = TRUE)) {
  suppressPackageStartupMessages(library(shiny))
}

# Path-safe app root detection
app_root <- if (file.exists("global.R")) {
  normalizePath(getwd(), winslash = "/", mustWork = FALSE)
} else if (!is.null(sys.frame(1)$ofile)) {
  normalizePath(dirname(sys.frame(1)$ofile), winslash = "/", mustWork = FALSE)
} else {
  normalizePath(".", winslash = "/", mustWork = FALSE)
}
assign("CELESTIAL_APP_ROOT", app_root, envir = .GlobalEnv)

source(file.path(app_root, "global.R"), local = FALSE)

# Startup health check (reuses CELESTIAL_LOAD and sources modules once)
CELESTIAL_HEALTH <- run_startup_check(
  app_root,
  load_result = CELESTIAL_LOAD,
  source_modules = TRUE,
  module_env = globalenv()
)

if (!CELESTIAL_HEALTH$launch_ok) {
  ui <- blocking_health_ui(CELESTIAL_HEALTH)
  server <- function(input, output, session) {}
  shinyApp(ui = ui, server = server)
} else {
  # ============================================================================
  # UI (all sidebar tabs are always shown; non-core packages load on demand)
  # ============================================================================
  # Single empty-state helper for analysis tabs that require a loaded dataset
  dataset_tab_item <- function(tabName, ..., hide_when_empty = TRUE) {
    tabItem(
      tabName = tabName,
      tags$div(
        class = if (hide_when_empty) "needs-dataset-wrap needs-dataset-exclusive" else "needs-dataset-wrap",
        tags$div(
          class = "empty-dataset-state",
          role = "status",
          tags$p(class = "empty-dataset-text", "Load a dataset in Import & Preview to start."),
          tags$button(
            type = "button",
            class = "btn btn-primary btn-sm go-import-btn",
            onclick = "goToImportTab()",
            icon("file-upload"), " Import & Preview"
          )
        ),
        tags$div(class = "needs-dataset-content", ...)
      )
    )
  }

  ui <- dashboardPage(
    title = "Celestial R",  # else the tab shows the header HTML
    skin = "purple",
    dashboardHeader(
      title = tags$div(
        class = "brand-unified",
        tags$img(
          src = "logo.svg",
          alt = "",
          `aria-hidden` = "true",
          class = "brand-logo",
          width = "28",
          height = "28"
        ),
        tags$span(class = "brand-text", "Celestial R")
      ),
      titleWidth = 250,
      tags$li(
        class = "dropdown editor-toolbar",
        conditionalPanel("input.sidebar_menu == 'tab_editor'",
                         dataEditorToolbarUI("data_editor"))
      ),
      tags$li(
        class = "dropdown",
        tags$button(
          type = "button", id = "toggle_fullscreen", class = "fullscreen-btn",
          title = "Full screen", `aria-label` = "Toggle full screen",
          onclick = "document.fullscreenElement ? document.exitFullscreen() : document.documentElement.requestFullscreen()",
          tags$i(class = "fas fa-expand", `aria-hidden` = "true")
        )
      ),
      tags$li(
        class = "dropdown",
        tags$div(
          class = "theme-switch-container",
          actionLink(
            "toggle_theme",
            label = tags$span(
              class = "theme-toggle",
              tags$i(class = "fas fa-sun", `aria-hidden` = "true"),
              tags$i(class = "fas fa-moon", `aria-hidden` = "true")
            ),
            icon = NULL,
            class = "theme-toggle-btn",
            role = "button",
            `aria-label` = "Toggle color theme",
            `aria-pressed` = "false",
            title = "Toggle light/dark theme"
          )
        )
      )
    ),
    dashboardSidebar(
      width = 250,
      sidebarMenu(
        id = "sidebar_menu",
        menuItem("Data", icon = icon("database"), startExpanded = TRUE,
          menuSubItem("Import & Preview", tabName = "tab_import", icon = icon("file-upload")),
          menuSubItem("Data Editor", tabName = "tab_editor", icon = icon("table")),
          menuSubItem("Transform", tabName = "tab_transform", icon = icon("exchange-alt"))
        ),
        menuItem("Analyze", icon = icon("chart-bar"), startExpanded = FALSE,
          menuSubItem("Descriptives", tabName = "tab_descriptive", icon = icon("list-ol")),
          menuSubItem("Cross-Tabs", tabName = "tab_crosstabs", icon = icon("th")),
          menuSubItem("Compare Means", tabName = "tab_compare", icon = icon("balance-scale")),
          menuSubItem("Correlation", tabName = "tab_correlation", icon = icon("project-diagram")),
          menuSubItem("Logistic Regression", tabName = "tab_logistic", icon = icon("divide"))
        ),
        menuItem("Survival", icon = icon("heartbeat"), startExpanded = FALSE,
          menuSubItem("KM Curves", tabName = "tab_km", icon = icon("chart-line")),
          menuSubItem("Cox Regression", tabName = "tab_cox", icon = icon("calculator")),
          menuSubItem("PH Assumption", tabName = "tab_ph", icon = icon("check-circle")),
          menuSubItem("Competing Risks", tabName = "tab_competing", icon = icon("code-branch")),
          menuSubItem("Landmark", tabName = "tab_landmark", icon = icon("clock")),
          menuSubItem("RMST", tabName = "tab_rmst", icon = icon("ruler-horizontal")),
          menuSubItem("Subgroup Analysis", tabName = "tab_subgroup", icon = icon("sitemap")),
          menuSubItem("Nomogram", tabName = "tab_nomogram", icon = icon("compass"))
        ),
        menuItem("Causal & Design", icon = icon("clipboard-list"), startExpanded = FALSE,
          menuSubItem("Propensity Score Matching", tabName = "tab_psm", icon = icon("balance-scale")),
          menuSubItem("CONSORT & Arm Balance", tabName = "tab_study_design", icon = icon("sitemap")),
          menuSubItem("Sample Size / Power", tabName = "tab_power", icon = icon("calculator"))
        ),
        menuItem("Toxicity", icon = icon("briefcase-medical"), startExpanded = FALSE,
          menuSubItem("Dose-Toxicity Correlation", tabName = "tab_dose_tox", icon = icon("radiation")),
          menuSubItem("AE Summary (CTCAE)", tabName = "tab_ae_summary", icon = icon("notes-medical"))
        ),
        menuItem("Oncology", icon = icon("ribbon"), startExpanded = FALSE,
          menuSubItem("Response Plots", tabName = "tab_response", icon = icon("chart-area"))
        ),
        menuItem("System Status", tabName = "tab_health", icon = icon("heart-pulse")),
        menuItem("Export", tabName = "tab_export", icon = icon("download"))
      )
    ),
    dashboardBody(
      tags$head(
        tags$link(rel = "icon", type = "image/svg+xml", href = "logo.svg"),
        tags$link(rel = "stylesheet", type = "text/css", href = "custom.css"),
        tags$script(src = "theme_manager.js"),
        tags$script(HTML("
          // AdminLTE icon rail when collapsed, so the sidebar hamburger stays reachable
          $(function() { document.body.classList.add('sidebar-mini'); });
          function goToImportTab() {
            var link = document.querySelector('.sidebar-menu a[data-value=\"tab_import\"]');
            if (link) {
              var parentTree = link.closest('li.treeview');
              if (parentTree && !parentTree.classList.contains('active')) {
                var toggle = parentTree.querySelector(':scope > a');
                if (toggle) toggle.click();
              }
            }
            if (window.Shiny) {
              Shiny.setInputValue('go_to_import', Date.now(), {priority: 'event'});
            }
          }
          (function registerDatasetHandler() {
            function bind() {
              if (window._celestialDatasetHandlerBound || !window.Shiny || !Shiny.addCustomMessageHandler) return;
              window._celestialDatasetHandlerBound = true;
              Shiny.addCustomMessageHandler('datasetLoaded', function(msg) {
                document.body.classList.toggle('has-dataset', !!(msg && msg.loaded));
                $(window).trigger('resize');
              });
            }
            bind();
            $(document).on('shiny:connected', bind);
          })();
          function copyTableToClipboard(containerId) {
            var el = document.getElementById(containerId);
            if (!el) { alert('Container not found: ' + containerId); return; }
            var table = el.getElementsByTagName('table')[0];
            if (!table) { alert('Table not found in container: ' + containerId); return; }
            var range = document.createRange();
            range.selectNode(table);
            window.getSelection().removeAllRanges();
            window.getSelection().addRange(range);
            try { document.execCommand('copy'); } catch (err) { console.error(err); }
            window.getSelection().removeAllRanges();
          }
          function copyManuscriptText(elementId) {
            var el = document.getElementById(elementId);
            if (!el) { alert('Text not found.'); return; }
            var prose = el.querySelector('.manuscript-prose');
            var text = prose ? prose.innerText : el.innerText;
            if (!text || !text.trim()) { alert('Nothing to copy.'); return; }
            if (navigator.clipboard && navigator.clipboard.writeText) {
              navigator.clipboard.writeText(text).then(function() {
                Shiny.setInputValue('manuscript_copied', Date.now(), {priority: 'event'});
              }).catch(function() { fallbackCopy(text); });
            } else {
              fallbackCopy(text);
            }
            function fallbackCopy(t) {
              var ta = document.createElement('textarea');
              ta.value = t;
              document.body.appendChild(ta);
              ta.select();
              try { document.execCommand('copy'); } catch (err) { console.error(err); }
              document.body.removeChild(ta);
            }
          }
        ")),
        tags$link(rel = "stylesheet",
                  href = "https://fonts.googleapis.com/css2?family=Inter:wght@300;400;500;600;700&display=swap")
      ),
      shinyjs::useShinyjs(),
      tabItems(
        tabItem(tabName = "tab_import", dataImportUI("data_import")),
        dataset_tab_item("tab_editor", dataEditorUI("data_editor")),
        dataset_tab_item("tab_transform", dataTransformUI("data_transform")),
        dataset_tab_item("tab_descriptive", descriptiveUI("descriptive")),
        dataset_tab_item("tab_crosstabs", crosstabsUI("crosstabs")),
        dataset_tab_item("tab_compare", compareMeansUI("compare_means")),
        dataset_tab_item("tab_correlation", correlationUI("correlation")),
        dataset_tab_item("tab_logistic", logisticUI("logistic")),
        dataset_tab_item("tab_km", kmSurvivalUI("km_survival")),
        dataset_tab_item("tab_cox", coxUI("cox")),
        dataset_tab_item("tab_ph", phTestUI("ph_test")),
        dataset_tab_item("tab_competing", competingRisksUI("competing_risks")),
        dataset_tab_item("tab_landmark", landmarkUI("landmark")),
        dataset_tab_item("tab_rmst", rmstUI("rmst")),
        dataset_tab_item("tab_subgroup", subgroupUI("subgroup")),
        dataset_tab_item("tab_nomogram", nomogramUI("nomogram")),
        dataset_tab_item("tab_psm", psmUI("psm")),
        dataset_tab_item("tab_study_design", studyDesignUI("study_design"), hide_when_empty = FALSE),
        tabItem(tabName = "tab_power", powerUI("power")),
        dataset_tab_item("tab_dose_tox", doseToxicityUI("dose_tox")),
        dataset_tab_item("tab_ae_summary", aeSummaryUI("ae_summary")),
        dataset_tab_item("tab_response", responseUI("response")),
        tabItem(tabName = "tab_health", healthUI("health")),
        tabItem(tabName = "tab_export", exportUI("export"))
      ),
      tags$footer(
        class = "footer-unified",
        tags$p(class = "text-sm-footer",
               HTML(paste0("&copy; 2027 <span class='gradient-text-alt'>Dr. MAT Asar</span>. All rights reserved.")))
      )
    )
  )

  # ============================================================================
  # Server
  # ============================================================================
  server <- function(input, output, session) {
    observeEvent(input$toggle_theme, {
      session$sendCustomMessage("toggleTheme", list())
    })

    observeEvent(input$manuscript_copied, {
      showNotification("Manuscript text copied to clipboard.", type = "message", duration = 3)
    }, ignoreInit = TRUE)

    # ---------------------------
    # On-demand package installer & attacher
    # ---------------------------
    pkg_version <- reactiveVal(0L)
    session$userData$pkg_version <- pkg_version
    avail_cache <- NULL
    pending_install <- reactiveVal(NULL)

    request_packages <- function(pkgs, label, on_ready = NULL) {
      pkgs <- unique(as.character(pkgs))
      pkgs <- pkgs[!is.na(pkgs) & nzchar(pkgs)]
      if (length(pkgs) == 0L) {
        if (!is.null(on_ready)) on_ready()
        return(TRUE)
      }

      missing_direct <- pkgs[!vapply(pkgs, requireNamespace, logical(1L), quietly = TRUE)]

      if (length(missing_direct) == 0L) {
        to_attach <- setdiff(pkgs, CELESTIAL_NAMESPACE_ONLY)
        not_attached <- to_attach[!paste0("package:", to_attach) %in% search()]
        ns_only <- intersect(pkgs, CELESTIAL_NAMESPACE_ONLY)
        ns_not_loaded <- ns_only[!vapply(ns_only, isNamespaceLoaded, logical(1L))]
        to_load <- c(not_attached, ns_not_loaded)

        if (length(to_load) > 0L) {
          shiny::withProgress(message = paste0("Loading ", label, "..."), value = 0, {
            n_load <- length(to_load)
            for (i in seq_along(to_load)) {
              shiny::setProgress(value = (i - 1) / n_load, detail = to_load[i])
              attach_celestial_packages(to_load[i])
              shiny::setProgress(value = i / n_load)
            }
          })
          pkg_version(pkg_version() + 1L)
        }
        if (!is.null(on_ready)) on_ready()
        return(TRUE)
      }

      if (is.null(avail_cache)) {
        shiny::withProgress(message = paste0("Checking packages for ", label, "..."), value = 0.3, {
          avail_cache <<- fetch_available_packages()
          shiny::setProgress(value = 1)
        })
      }

      avail_for_resolve <- if (is.null(avail_cache)) {
        matrix(character(0), nrow = 0L, ncol = 0L)
      } else {
        avail_cache
      }
      install_order <- resolve_missing_packages(pkgs, avail = avail_for_resolve)
      offline <- isTRUE(attr(install_order, "offline"))
      dep_only <- setdiff(install_order, missing_direct)

      pending_install(list(
        label = label,
        requested = pkgs,
        install_order = install_order,
        offline = offline,
        on_ready = on_ready
      ))

      showModal(modalDialog(
        title = paste0("Install packages for ", label),
        tags$p(
          "The ", tags$strong(label), " analysis requires ",
          tags$strong(length(install_order)),
          " package(s) that are not yet installed",
          if (length(dep_only) > 0L) {
            paste0(" (", length(missing_direct), " direct + ", length(dep_only), " dependencies)")
          } else {
            ""
          },
          ":"
        ),
        if (offline) {
          tags$p(
            class = "text-warning",
            icon("exclamation-triangle"),
            " Could not reach the package repository to resolve dependencies. Check your internet connection."
          )
        },
        tags$div(
          style = "max-height: 240px; overflow-y: auto; border: 1px solid var(--color-border); border-radius: 4px; padding: 8px 12px;",
          tags$ul(
            style = "margin-bottom: 0;",
            lapply(install_order, function(p) {
              tags$li(
                tags$code(p),
                if (p %in% missing_direct) {
                  tags$span(class = "text-muted", " (required)")
                } else {
                  tags$span(class = "text-muted", " (dependency)")
                }
              )
            })
          )
        ),
        easyClose = FALSE,
        footer = tagList(
          actionButton("pkg_install_cancel", "Not now", class = "btn-default"),
          actionButton("pkg_install_confirm", "Download and install",
                       class = "btn-primary", icon = icon("download"))
        )
      ))

      FALSE
    }

    observeEvent(input$sidebar_menu, {
      tab <- input$sidebar_menu
      pkgs <- tab_packages(tab)
      if (length(pkgs) > 0L) {
        request_packages(pkgs = pkgs, label = tab_label(tab))
      }
    }, ignoreNULL = TRUE)

    observeEvent(input$pkg_install_cancel, {
      pending_install(NULL)
      removeModal()
    })

    observeEvent(input$pkg_install_confirm, {
      req_info <- pending_install()
      pending_install(NULL)
      removeModal()
      if (is.null(req_info)) return(invisible(NULL))

      target_lib <- celestial_target_library()
      repos <- celestial_cran_repos()
      order_pkgs <- req_info$install_order

      if (isTRUE(req_info$offline)) {
        avail_now <- fetch_available_packages(repos = repos)
        if (!is.null(avail_now)) {
          avail_cache <<- avail_now
          order_pkgs <- resolve_missing_packages(req_info$requested, avail = avail_now)
          req_info$offline <- FALSE
        } else {
          showModal(modalDialog(
            title = "Package installation failed",
            tags$p(
              "Could not reach the package repository (",
              tags$code(unname(repos[1L])),
              "). The following package(s) could not be installed for ",
              tags$strong(req_info$label), ":"
            ),
            tags$ul(lapply(order_pkgs, function(p) tags$li(tags$code(p)))),
            tags$p(class = "text-muted", "Check your internet connection and try again."),
            easyClose = TRUE,
            footer = modalButton("Close")
          ))
          return(invisible(NULL))
        }
      }

      n <- length(order_pkgs)
      failed <- character(0)

      if (n > 0L) {
        shiny::withProgress(
          message = sprintf("Installing %s (1 of %d)", order_pkgs[1L], n),
          value = 0,
          {
            for (i in seq_along(order_pkgs)) {
              pkg <- order_pkgs[i]
              shiny::setProgress(
                value = (i - 1) / n,
                message = sprintf("Installing %s (%d of %d)", pkg, i, n)
              )
              ok <- install_celestial_package(
                pkg = pkg,
                lib = target_lib,
                repos = repos,
                dependencies = FALSE
              )
              if (!isTRUE(ok)) {
                failed <- c(failed, pkg)
              }
              shiny::setProgress(value = i / n)
            }
          }
        )
      }

      still_missing <- req_info$requested[!vapply(req_info$requested, requireNamespace, logical(1L), quietly = TRUE)]
      failed <- unique(c(failed, still_missing))

      if (length(failed) > 0L) {
        pkg_version(pkg_version() + 1L)
        showModal(modalDialog(
          title = "Package installation failed",
          tags$p(
            "The following package(s) failed to install for ",
            tags$strong(req_info$label), ":"
          ),
          tags$ul(lapply(failed, function(p) tags$li(tags$code(p)))),
          tags$p(class = "text-muted", "Check your internet connection or install them manually. The app remains active."),
          easyClose = TRUE,
          footer = modalButton("Close")
        ))
        return(invisible(NULL))
      }

      attach_res <- attach_celestial_packages(req_info$requested)
      attach_failed <- names(attach_res)[!attach_res]
      pkg_version(pkg_version() + 1L)

      if (length(attach_failed) > 0L) {
        showModal(modalDialog(
          title = "Package load failed",
          tags$p("The following installed package(s) could not be loaded:"),
          tags$ul(lapply(attach_failed, function(p) tags$li(tags$code(p)))),
          easyClose = TRUE,
          footer = modalButton("Close")
        ))
      } else {
        showNotification(
          paste0(req_info$label, " packages installed and ready."),
          type = "message", duration = 5
        )
        if (!is.null(req_info$on_ready)) {
          req_info$on_ready()
        }
      }
    })

    psm_store <- reactiveValues(matched_data = NULL, weights_col = NULL, treatment_var = NULL, ready = FALSE)

    # Single working data store preserving SPSS/Stata metadata (haven_labelled,
    # variable labels, missing values, format.spss). Analysis modules receive
    # the plain analysis view via as_analysis(data_store()).
    data_store <- reactiveVal(NULL)
    undo_stack <- reactiveVal(list())
    dataset <- reactive({
      as_analysis(data_store())
    })

    observe({
      df <- data_store()
      has_data <- !is.null(df)
      session$sendCustomMessage("datasetLoaded", list(loaded = has_data))
    })

    observeEvent(input$go_to_import, {
      updateTabItems(session, "sidebar_menu", selected = "tab_import")
    })

    dataImportServer(
      "data_import",
      data_store = data_store,
      active_dataset = dataset,
      on_upload = function() undo_stack(list()),
      current_theme = reactive(input$current_theme)
    )
    dataEditorServer(
      "data_editor",
      data_store = data_store,
      undo_stack = undo_stack,
      current_theme = reactive(input$current_theme)
    )
    dataTransformServer(
      "data_transform",
      data_store = data_store,
      undo_stack = undo_stack,
      current_theme = reactive(input$current_theme)
    )

    # A matched cohort from a previous dataset must never leak into analyses
    # run on a newly-uploaded or modified dataset (see resolve_analysis_dataset()).
    observeEvent(data_store(), {
      if (isTRUE(psm_store$ready)) {
        psm_store$ready <- FALSE
        psm_store$matched_data <- NULL
        psm_store$weights_col <- NULL
        psm_store$treatment_var <- NULL
      }
    }, ignoreNULL = FALSE)

    descriptiveServer("descriptive", dataset, reactive(input$current_theme))
    crosstabsServer("crosstabs", dataset, reactive(input$current_theme))
    compareMeansServer("compare_means", dataset, reactive(input$current_theme))
    correlationServer("correlation", dataset, reactive(input$current_theme))
    logisticServer("logistic", dataset, reactive(input$current_theme))

    kmSurvivalServer("km_survival", dataset, reactive(input$current_theme), psm_store = psm_store)
    coxServer("cox", dataset, reactive(input$current_theme), psm_store = psm_store)
    phTestServer("ph_test", dataset, reactive(input$current_theme))
    competingRisksServer("competing_risks", dataset, reactive(input$current_theme))
    landmarkServer("landmark", dataset, reactive(input$current_theme))
    rmstServer("rmst", dataset, reactive(input$current_theme))
    subgroupServer("subgroup", dataset, reactive(input$current_theme))
    nomogramServer("nomogram", dataset, reactive(input$current_theme))
    psmServer("psm", dataset, psm_store, reactive(input$current_theme),
              request_packages = request_packages)
    studyDesignServer("study_design", dataset, reactive(input$current_theme))
    powerServer("power", dataset, reactive(input$current_theme))
    doseToxicityServer("dose_tox", dataset, reactive(input$current_theme))
    aeSummaryServer("ae_summary", dataset, reactive(input$current_theme))

    responseServer("response", dataset, reactive(input$current_theme))

    healthServer("health", CELESTIAL_HEALTH, pkg_version = pkg_version)
    exportServer("export", data_store)

    observe({
      msg <- tagList(
        tags$b("Celestial R loaded successfully!"),
        tags$br(),
        tags$small("Upload a dataset to begin analysis. Analysis packages load on demand.")
      )
      showNotification(msg, type = "message", duration = 6)
    }) |> bindEvent(TRUE, once = TRUE)
  }

  shinyApp(ui = ui, server = server)
}
