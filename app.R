# ============================================================================
# OncoDash R — Oncology Research Analysis Suite
# ============================================================================

library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(shinyjs)

# Path-safe app root detection
app_root <- if (file.exists("global.R")) {
  normalizePath(getwd(), winslash = "/", mustWork = FALSE)
} else if (!is.null(sys.frame(1)$ofile)) {
  normalizePath(dirname(sys.frame(1)$ofile), winslash = "/", mustWork = FALSE)
} else {
  normalizePath(".", winslash = "/", mustWork = FALSE)
}
assign("ONCODASH_APP_ROOT", app_root, envir = .GlobalEnv)

source(file.path(app_root, "global.R"), local = FALSE)

# Startup health check
ONCODASH_HEALTH <- run_startup_check(app_root)

if (!ONCODASH_HEALTH$launch_ok) {
  ui <- blocking_health_ui(ONCODASH_HEALTH)
  server <- function(input, output, session) {}
  shinyApp(ui = ui, server = server)
} else {
  # Source all modules
  module_dir <- file.path(app_root, "modules")
  module_files <- sort(list.files(module_dir, pattern = "\\.R$", full.names = TRUE))
  for (f in module_files) {
    tryCatch(source(f, local = FALSE), error = function(e) {
      message("Warning: Could not source module '", basename(f), "': ", e$message)
    })
  }

  tab_ok <- function(name) tab_available(name, ONCODASH_HEALTH$load_result)

  # ============================================================================
  # UI
  # ============================================================================
  ui <- dashboardPage(
    skin = "purple",
    dashboardHeader(
      title = tags$div(
        class = "brand-unified",
        tags$i(class = "fas fa-dna", style = "font-size:24px;margin-right:8px;color:#a78bfa;"),
        tags$span(class = "brand-text", "OncoDash R")
      ),
      titleWidth = 250,
      tags$li(
        class = "dropdown",
        tags$div(
          class = "theme-switch-container",
          actionLink("toggle_theme", label = tags$div(
            class = "theme-toggle",
            tags$i(class = "fas fa-sun"),
            tags$i(class = "fas fa-moon")
          ), icon = NULL)
        )
      )
    ),
    dashboardSidebar(
      width = 250,
      sidebarMenu(
        id = "sidebar_menu",
        menuItem("Data", icon = icon("database"), startExpanded = TRUE,
          menuSubItem("Import & Preview", tabName = "tab_import", icon = icon("file-upload")),
          menuSubItem("Transform", tabName = "tab_transform", icon = icon("exchange-alt")),
          if (tab_ok("tab_genomic")) {
            menuSubItem("Genomic Import", tabName = "tab_genomic", icon = icon("dna"))
          }
        ),
        menuItem("Analyze", icon = icon("chart-bar"), startExpanded = FALSE,
          menuSubItem("Descriptives", tabName = "tab_descriptive", icon = icon("list-ol")),
          menuSubItem("Cross-Tabs", tabName = "tab_crosstabs", icon = icon("th")),
          menuSubItem("Compare Means", tabName = "tab_compare", icon = icon("balance-scale")),
          menuSubItem("Correlation", tabName = "tab_correlation", icon = icon("project-diagram")),
          menuSubItem("Logistic Regression", tabName = "tab_logistic", icon = icon("divide"))
        ),
        if (tab_ok("tab_km")) {
          menuItem("Survival", icon = icon("heartbeat"), startExpanded = FALSE,
            menuSubItem("KM Curves", tabName = "tab_km", icon = icon("chart-line")),
            menuSubItem("Cox Regression", tabName = "tab_cox", icon = icon("calculator")),
            menuSubItem("PH Assumption", tabName = "tab_ph", icon = icon("check-circle")),
            menuSubItem("Competing Risks", tabName = "tab_competing", icon = icon("code-branch")),
            menuSubItem("Landmark", tabName = "tab_landmark", icon = icon("clock")),
            menuSubItem("RMST", tabName = "tab_rmst", icon = icon("ruler-horizontal")),
            menuSubItem("Subgroup Analysis", tabName = "tab_subgroup", icon = icon("sitemap"))
          )
        },
        if (any(c(tab_ok("tab_oncoprint"), tab_ok("tab_heatmap"), tab_ok("tab_de"),
                  tab_ok("tab_pathway"), tab_ok("tab_biomarkers"), tab_ok("tab_cnv")))) {
          menuItem("Genomics", icon = icon("microscope"), startExpanded = FALSE,
            if (tab_ok("tab_oncoprint")) menuSubItem("Oncoprint", tabName = "tab_oncoprint", icon = icon("th")),
            if (tab_ok("tab_heatmap")) menuSubItem("Expression Heatmap", tabName = "tab_heatmap", icon = icon("fire")),
            if (tab_ok("tab_de")) menuSubItem("Differential Expression", tabName = "tab_de", icon = icon("chart-line")),
            if (tab_ok("tab_pathway")) menuSubItem("Pathway / GSEA", tabName = "tab_pathway", icon = icon("project-diagram")),
            if (tab_ok("tab_biomarkers")) menuSubItem("Biomarkers", tabName = "tab_biomarkers", icon = icon("vial")),
            if (tab_ok("tab_cnv")) menuSubItem("Copy Number", tabName = "tab_cnv", icon = icon("copy"))
          )
        },
        menuItem("Oncology", icon = icon("ribbon"), startExpanded = FALSE,
          menuSubItem("Response Plots", tabName = "tab_response", icon = icon("chart-area"))
        ),
        menuItem("System Status", tabName = "tab_health", icon = icon("heart-pulse")),
        menuItem("Export", tabName = "tab_export", icon = icon("download"))
      )
    ),
    dashboardBody(
      tags$head(
        tags$link(rel = "stylesheet", type = "text/css", href = "custom.css"),
        tags$script(src = "theme_manager.js"),
        tags$script(HTML("
          Shiny.addCustomMessageHandler('oncodash_abort', function(message) {
            console.log('OncoDash analysis aborted', message);
          });
        ")),
        tags$script(HTML("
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
        tabItem(tabName = "tab_transform", dataTransformUI("data_transform")),
        if (tab_ok("tab_genomic")) tabItem(tabName = "tab_genomic", genomicImportUI("genomic_import")),
        tabItem(tabName = "tab_descriptive", descriptiveUI("descriptive")),
        tabItem(tabName = "tab_crosstabs", crosstabsUI("crosstabs")),
        tabItem(tabName = "tab_compare", compareMeansUI("compare_means")),
        tabItem(tabName = "tab_correlation", correlationUI("correlation")),
        tabItem(tabName = "tab_logistic", logisticUI("logistic")),
        if (tab_ok("tab_km")) tabItem(tabName = "tab_km", kmSurvivalUI("km_survival")),
        if (tab_ok("tab_km")) tabItem(tabName = "tab_cox", coxUI("cox")),
        if (tab_ok("tab_km")) tabItem(tabName = "tab_ph", phTestUI("ph_test")),
        if (tab_ok("tab_km")) tabItem(tabName = "tab_competing", competingRisksUI("competing_risks")),
        if (tab_ok("tab_km")) tabItem(tabName = "tab_landmark", landmarkUI("landmark")),
        if (tab_ok("tab_km")) tabItem(tabName = "tab_rmst", rmstUI("rmst")),
        if (tab_ok("tab_km")) tabItem(tabName = "tab_subgroup", subgroupUI("subgroup")),
        tabItem(tabName = "tab_response", responseUI("response")),
        if (tab_ok("tab_oncoprint")) tabItem(tabName = "tab_oncoprint", oncoprintUI("oncoprint")),
        if (tab_ok("tab_heatmap")) tabItem(tabName = "tab_heatmap", heatmapUI("heatmap")),
        if (tab_ok("tab_de")) tabItem(tabName = "tab_de", differentialExpressionUI("de")),
        if (tab_ok("tab_pathway")) tabItem(tabName = "tab_pathway", pathwayUI("pathway")),
        if (tab_ok("tab_biomarkers")) tabItem(tabName = "tab_biomarkers", biomarkersUI("biomarkers")),
        if (tab_ok("tab_cnv")) tabItem(tabName = "tab_cnv", cnvUI("cnv")),
        tabItem(tabName = "tab_health", healthUI("health")),
        tabItem(tabName = "tab_export", exportUI("export"))
      ),
      tags$footer(
        class = "footer-unified",
        tags$p(class = "text-sm-footer",
               HTML(paste0("&copy; 2026 <span class='gradient-text-alt'>et Celestosapien</span>. All rights reserved.")))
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

    genomic_store <- reactiveValues(
      maf = NULL, maf_df = NULL, expr = NULL, expr_is_counts = FALSE,
      clinical = NULL, cnv = NULL, gmt = NULL, sample_id_col = NULL,
      de_results = NULL, tmb = NULL, msi = NULL
    )

    data_ref <- list(r = NULL)
    data_ref$dataset_raw <- dataImportServer(
      "data_import",
      active_dataset = reactive({
        r <- data_ref$r
        if (is.null(r)) NULL else r()
      })
    )
    data_ref$r <- dataTransformServer("data_transform", data_ref$dataset_raw)
    dataset_raw <- data_ref$dataset_raw
    dataset <- data_ref$r

    if (tab_ok("tab_genomic")) genomicImportServer("genomic_import", genomic_store)

    descriptiveServer("descriptive", dataset, reactive(input$current_theme))
    crosstabsServer("crosstabs", dataset, reactive(input$current_theme))
    compareMeansServer("compare_means", dataset, reactive(input$current_theme))
    correlationServer("correlation", dataset, reactive(input$current_theme))
    logisticServer("logistic", dataset, reactive(input$current_theme))

    if (tab_ok("tab_km")) {
      kmSurvivalServer("km_survival", dataset, reactive(input$current_theme))
      coxServer("cox", dataset, reactive(input$current_theme))
      phTestServer("ph_test", dataset, reactive(input$current_theme))
      competingRisksServer("competing_risks", dataset, reactive(input$current_theme))
      landmarkServer("landmark", dataset, reactive(input$current_theme))
      rmstServer("rmst", dataset, reactive(input$current_theme))
      subgroupServer("subgroup", dataset, reactive(input$current_theme))
    }

    responseServer("response", dataset, reactive(input$current_theme))

    if (tab_ok("tab_oncoprint")) oncoprintServer("oncoprint", genomic_store, reactive(input$current_theme))
    if (tab_ok("tab_heatmap")) heatmapServer("heatmap", genomic_store, reactive(input$current_theme))
    if (tab_ok("tab_de")) differentialExpressionServer("de", genomic_store, reactive(input$current_theme))
    if (tab_ok("tab_pathway")) pathwayServer("pathway", genomic_store, reactive(input$current_theme))
    if (tab_ok("tab_biomarkers")) biomarkersServer("biomarkers", genomic_store, reactive(input$current_theme))
    if (tab_ok("tab_cnv")) cnvServer("cnv", genomic_store, reactive(input$current_theme))

    healthServer("health", ONCODASH_HEALTH)
    exportServer("export", dataset, genomic_store)

    observe({
      msg <- tagList(
        tags$b("OncoDash R loaded successfully!"),
        tags$br(),
        if (!ONCODASH_HEALTH$molecular_ok) {
          tagList(tags$small("Molecular modules limited — see System Status."), tags$br())
        },
        tags$small("Upload a dataset to begin analysis.")
      )
      showNotification(msg, type = "message", duration = 6)
    }) |> bindEvent(TRUE, once = TRUE)
  }

  shinyApp(ui = ui, server = server)
}
