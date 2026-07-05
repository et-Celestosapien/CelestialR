# ============================================================================
# OncoDash R — Oncology Research Analysis Suite
# ============================================================================
# Main application entry point
# Combines SPSS-like user-friendliness with the statistical power of R
# ============================================================================

library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(shinyjs)

# Source global dependencies, helpers, and theme
source("global.R")

# Source all modules
module_dir <- file.path(getwd(), "modules")
module_files <- list.files(module_dir, pattern = "\\.R$", full.names = TRUE)
for (f in module_files) {
  tryCatch(source(f), error = function(e) {
    message("Warning: Could not source module '", basename(f), "': ", e$message)
  })
}

# ============================================================================
# UI
# ============================================================================
ui <- dashboardPage(
  skin = "purple",

  # --- Header ---
  dashboardHeader(
    title = tags$div(
      class = "brand-unified",
      tags$img(src = "logo.png", alt = "OncoDash Logo", style = "height:30px;"),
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

  # --- Sidebar ---
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      id = "sidebar_menu",

      # Data Section
      menuItem("Data", icon = icon("database"), startExpanded = TRUE,
        menuSubItem("Import & Preview", tabName = "tab_import",
                    icon = icon("file-upload")),
        menuSubItem("Transform", tabName = "tab_transform",
                    icon = icon("exchange-alt"))
      ),

      # General Analysis
      menuItem("Analyze", icon = icon("chart-bar"), startExpanded = FALSE,
        menuSubItem("Descriptives", tabName = "tab_descriptive",
                    icon = icon("list-ol")),
        menuSubItem("Cross-Tabs", tabName = "tab_crosstabs", icon = icon("th")),
        menuSubItem("Compare Means", tabName = "tab_compare",
                    icon = icon("balance-scale")),
        menuSubItem("Correlation", tabName = "tab_correlation",
                    icon = icon("project-diagram")),
        menuSubItem("Logistic Regression", tabName = "tab_logistic",
                    icon = icon("divide"))
      ),

      # Survival Analysis
      menuItem("Survival", icon = icon("heartbeat"), startExpanded = FALSE,
        menuSubItem("KM Curves", tabName = "tab_km", icon = icon("chart-line")),
        menuSubItem("Cox Regression", tabName = "tab_cox",
                    icon = icon("calculator")),
        menuSubItem("PH Assumption", tabName = "tab_ph",
                    icon = icon("check-circle")),
        menuSubItem("Competing Risks", tabName = "tab_competing",
                    icon = icon("code-branch")),
        menuSubItem("Landmark", tabName = "tab_landmark", icon = icon("clock")),
        menuSubItem("RMST", tabName = "tab_rmst",
                    icon = icon("ruler-horizontal")),
        menuSubItem("Subgroup Analysis", tabName = "tab_subgroup",
                    icon = icon("sitemap"))
      ),

      # Oncology-Specific
      menuItem("Oncology", icon = icon("ribbon"), startExpanded = FALSE,
        menuSubItem("Response Plots", tabName = "tab_response",
                    icon = icon("chart-area"))
      ),

      # Export
      menuItem("Export", tabName = "tab_export", icon = icon("download"))
    )
  ),

  # --- Body ---
  dashboardBody(
    # Link custom assets
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css"),
      tags$script(src = "theme_manager.js"),
      tags$script(HTML("
        function copyTableToClipboard(containerId) {
          var el = document.getElementById(containerId);
          if (!el) {
            alert('Container not found: ' + containerId);
            return;
          }
          var table = el.getElementsByTagName('table')[0];
          if (!table) {
            alert('Table not found in container: ' + containerId);
            return;
          }
          var range = document.createRange();
          range.selectNode(table);
          window.getSelection().removeAllRanges();
          window.getSelection().addRange(range);
          try {
            document.execCommand('copy');
            // Using a simple toast-like feedback could be better but alert works
            console.log('Table copied to clipboard!');
          } catch (err) {
            console.error('Unable to copy table:', err);
          }
          window.getSelection().removeAllRanges();
        }
      ")),
      tags$link(rel = "stylesheet",
                href = "https://fonts.googleapis.com/css2?family=Inter:wght@300;400;500;600;700&display=swap")
    ),

    # Enable shinyjs
    shinyjs::useShinyjs(),

    tabItems(
      # Data
      tabItem(tabName = "tab_import", dataImportUI("data_import")),
      tabItem(tabName = "tab_transform", dataTransformUI("data_transform")),

      # General Analysis
      tabItem(tabName = "tab_descriptive", descriptiveUI("descriptive")),
      tabItem(tabName = "tab_crosstabs", crosstabsUI("crosstabs")),
      tabItem(tabName = "tab_compare", compareMeansUI("compare_means")),
      tabItem(tabName = "tab_correlation", correlationUI("correlation")),
      tabItem(tabName = "tab_logistic", logisticUI("logistic")),

      # Survival
      tabItem(tabName = "tab_km", kmSurvivalUI("km_survival")),
      tabItem(tabName = "tab_cox", coxUI("cox")),
      tabItem(tabName = "tab_ph", phTestUI("ph_test")),
      tabItem(tabName = "tab_competing", competingRisksUI("competing_risks")),
      tabItem(tabName = "tab_landmark", landmarkUI("landmark")),
      tabItem(tabName = "tab_rmst", rmstUI("rmst")),
      tabItem(tabName = "tab_subgroup", subgroupUI("subgroup")),

      # Oncology
      tabItem(tabName = "tab_response", responseUI("response")),

      # Export
      tabItem(tabName = "tab_export", exportUI("export"))
    ),

    # Unified Footer
    tags$footer(
      class = "footer-unified",
      tags$p(
        class = "text-sm-footer",
        HTML(paste0("&copy; 2026 <span class='gradient-text-alt'>",
                    "et Celestosapien</span>. All rights reserved."))
      )
    )
  )
)

# ============================================================================
# Server
# ============================================================================
server <- function(input, output, session) {

  # --- Theme Management ---
  # --- Theme Management ---
  observeEvent(input$toggle_theme, {
    session$sendCustomMessage("toggleTheme", list())
  })

  # --- Data Import (returns reactive dataset) ---
  dataset_raw <- dataImportServer("data_import")

  # --- Data Transform (returns reactive transformed dataset) ---
  dataset <- dataTransformServer("data_transform", dataset_raw)

  # --- General Analysis Modules ---
  descriptiveServer("descriptive", dataset, reactive(input$current_theme))
  crosstabsServer("crosstabs", dataset, reactive(input$current_theme))
  compareMeansServer("compare_means", dataset, reactive(input$current_theme))
  correlationServer("correlation", dataset, reactive(input$current_theme))
  logisticServer("logistic", dataset, reactive(input$current_theme))

  # --- Survival Modules ---
  kmSurvivalServer("km_survival", dataset, reactive(input$current_theme))
  coxServer("cox", dataset, reactive(input$current_theme))
  phTestServer("ph_test", dataset, reactive(input$current_theme))
  competingRisksServer("competing_risks", dataset,
                       reactive(input$current_theme))
  landmarkServer("landmark", dataset, reactive(input$current_theme))
  rmstServer("rmst", dataset, reactive(input$current_theme))
  subgroupServer("subgroup", dataset, reactive(input$current_theme))

  # --- Oncology ---
  responseServer("response", dataset, reactive(input$current_theme))

  # --- Export ---
  exportServer("export", dataset)

  # --- Startup notification ---
  observe({
    showNotification(
      tagList(
        tags$b("OncoDash R loaded successfully!"),
        tags$br(),
        tags$small("Upload a dataset to begin analysis.")
      ),
      type = "message", duration = 5
    )
  }) |> bindEvent(TRUE, once = TRUE)
}

# ============================================================================
# Run
# ============================================================================
shinyApp(ui = ui, server = server)

