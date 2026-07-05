# ============================================================================
# Module: Kaplan-Meier Survival Analysis (Refactored)
# ============================================================================

library(shiny)
library(shinydashboard)
library(survival)
library(survminer)
library(gt)

kmSurvivalUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "KM Settings", status = "primary", solidHeader = TRUE, width = 3,
        h5("Survival Variables"),
        uiOutput(ns("time_var_ui")),
        uiOutput(ns("event_var_ui")),
        uiOutput(ns("event_target_ui")),
        hr(),
        uiOutput(ns("strata_ui")),
        uiOutput(ns("strata_filter_ui")),
        uiOutput(ns("label_renamer_ui")),
        hr(),
        tabsetPanel(
          tabPanel("Plot", icon = icon("chart-line"),
            br(),
            textInput(ns("plot_title"), "Title", value = "Overall Survival"),
            textInput(ns("x_label"), "X-Axis", value = "Time (months)"),
            textInput(ns("y_label"), "Y-Axis", value = "Survival Probability"),
            textInput(ns("legend_title"), "Legend", value = "Strata"),
            hr(),
            numericInput(ns("line_thickness"), "Line Thickness", value = 1.2, min = 0.5, max = 5, step = 0.1),
            numericInput(ns("plot_width"), "Width (px)", value = 850, min = 400, step = 50),
            numericInput(ns("plot_height"), "Height (px)", value = 600, min = 400, step = 50),
            numericInput(ns("time_interval"), "Time Break", value = 12, min = 1, step = 1),
            numericInput(ns("base_font_size"), "Font Size", value = 14, min = 8, max = 28, step = 1),
            hr(),
            checkboxInput(ns("show_ci"), "Confidence Bands", FALSE),
            checkboxInput(ns("show_pval"), "P-value", TRUE),
            checkboxInput(ns("show_grid"), "Show Grid Lines", TRUE),
            checkboxInput(ns("show_censor"), "Censor Marks", TRUE),
            conditionalPanel(
              condition = sprintf("input['%s'] == true", ns("show_censor")),
              numericInput(ns("censor_size"), "Censor Size", value = 4.5, min = 1, max = 15, step = 0.5),
              selectInput(ns("censor_shape"), "Censor Shape",
                          choices = c("Cross (+)" = "3", "Vertical Line (|)" = "124"), selected = "124")
            ),
            checkboxInput(ns("show_median_lines"), "Median Lines", TRUE),
            checkboxInput(ns("show_median_labels"), "Median Labels", TRUE),
            conditionalPanel(
              condition = sprintf("input['%s'] == true", ns("show_median_labels")),
              checkboxInput(ns("show_median_ci"), "CI in Labels", FALSE)
            )
          ),
          tabPanel("Table", icon = icon("table"),
            br(),
            checkboxInput(ns("show_risk"), "Risk Table", TRUE),
            sliderInput(ns("risk_height"), "Table Height", min = 0.1, max = 0.6, value = 0.3, step = 0.05),
            numericInput(ns("table_font_size"), "Table Font Size", value = 4.5, min = 2, max = 10, step = 0.5),
            selectInput(ns("table_type"), "Table Data:",
                        choices = c("Number at risk" = "absolute",
                                    "Risk & Censored" = "nrisk_cumcensor",
                                    "Risk & Events" = "nrisk_cumevents",
                                    "Percentage" = "percentage")),
            checkboxInput(ns("clean_table_y"), "Clean Y-Axis", FALSE)
          )
        ),
        analysis_controls(ns)
      ),
      column(9,
        box(
          title = "Kaplan-Meier Curve", status = "primary", width = 12,
          plot_controls(ns, "km_main", "Plot"),
          withSpinner(uiOutput(ns("plot_ui")), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Survival Rates at Timepoints", status = "success", width = 6,
          table_controls(ns, "surv_rates"),
          div(id = ns("cont_surv_rates"),
            withSpinner(gt_output(ns("surv_rates")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Median Survival", status = "info", width = 6,
          table_controls(ns, "median"),
          div(id = ns("cont_median"),
            withSpinner(gt_output(ns("median_table")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Life Table", status = "primary", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          withSpinner(DT::dataTableOutput(ns("life_table")), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Pairwise Log-rank Comparisons", status = "warning", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          table_controls(ns, "pairwise"),
          div(id = ns("cont_pairwise"),
            withSpinner(gt_output(ns("pairwise_table")), type = 6, color = "#7c3aed")
          )
        )
      )
    )
  )
}

kmSurvivalServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # --- UI Selectors ---
    output$time_var_ui <- renderUI({
      req(dataset())
      selectInput(ns("time_var"), "Time Variable:", choices = names(dataset()))
    })

    output$event_var_ui <- renderUI({
      req(dataset())
      selectInput(ns("event_var"), "Event Variable:", choices = names(dataset()))
    })

    output$event_target_ui <- renderUI({
      req(dataset(), input$event_var)
      vals <- unique(na.omit(dataset()[[input$event_var]]))
      selectInput(ns("event_target"), "Event Value:", choices = vals)
    })

    output$strata_ui <- renderUI({
      req(dataset())
      selectInput(ns("strata_var"), "Stratification (Optional):",
                  choices = c("None", names(dataset())))
    })

    output$strata_filter_ui <- renderUI({
      req(dataset(), input$strata_var)
      if (isTRUE(input$strata_var == "None")) return(NULL)
      df <- as.data.frame(dataset())
      lvls <- levels(as.factor(df[[input$strata_var]]))
      selectizeInput(ns("strata_keep"), "Categories to Plot:", choices = lvls,
                     selected = lvls, multiple = TRUE)
    })

    output$label_renamer_ui <- renderUI({
      req(dataset(), input$strata_var)
      if (isTRUE(input$strata_var == "None")) return(NULL)
      df <- as.data.frame(dataset())
      lvls <- levels(as.factor(df[[input$strata_var]]))
      if (!is.null(input$strata_keep)) lvls <- intersect(lvls, input$strata_keep)
      if (length(lvls) == 0) return(NULL)
      tagList(hr(), h5("Rename Labels"),
        lapply(lvls, function(lvl) {
          textInput(ns(paste0("rename_", make.names(lvl))),
                    paste("Rename '", lvl, "':"), value = lvl)
        })
      )
    })

    # --- Reset Logic ---
    observeEvent(input$reset_module, {
      updateSelectInput(session, "time_var", selected = names(dataset())[1])
      updateSelectInput(session, "event_var", selected = names(dataset())[2])
      updateSelectInput(session, "strata_var", selected = "None")
    })

    # --- Prepared data ---
    km_data <- reactive({
      req(dataset(), input$time_var, input$event_var, input$event_target, input$strata_var)
      df_raw <- as.data.frame(dataset())

      if (isTRUE(input$strata_var == "None")) {
        df_clean <- df_raw[!is.na(df_raw[[input$time_var]]) & !is.na(df_raw[[input$event_var]]), ]
        df_plot <- data.frame(
          time = as.numeric(df_clean[[input$time_var]]),
          event = ifelse(df_clean[[input$event_var]] == input$event_target, 1, 0)
        )
        list(data = df_plot, formula = as.formula("Surv(time, event) ~ 1"), stratified = FALSE)
      } else {
        df_clean <- df_raw[!is.na(df_raw[[input$time_var]]) &
                             !is.na(df_raw[[input$event_var]]) &
                             !is.na(df_raw[[input$strata_var]]), ]

        if (!is.null(input$strata_keep) && length(input$strata_keep) > 0) {
          df_clean <- df_clean[df_clean[[input$strata_var]] %in% input$strata_keep, ]
        }
        validate(need(nrow(df_clean) > 0, "No data after filtering."))

        df_plot <- data.frame(
          time = as.numeric(df_clean[[input$time_var]]),
          event = ifelse(df_clean[[input$event_var]] == input$event_target, 1, 0),
          strata = as.factor(as.character(df_clean[[input$strata_var]]))
        )

        lvls <- levels(df_plot$strata)
        new_labels <- sapply(lvls, function(lvl) {
          val <- input[[paste0("rename_", make.names(lvl))]]
          if (is.null(val) || isTRUE(val == "")) lvl else as.character(val[1])
        })
        levels(df_plot$strata) <- new_labels

        list(data = df_plot, formula = as.formula("Surv(time, event) ~ strata"), stratified = TRUE)
      }
    }) %>% bindEvent(input$run_analysis)

    km_fit <- reactive({
      req(km_data())
      surv_fit(km_data()$formula, data = km_data()$data)
    })

    # --- Plotting ---
    km_plot_obj <- reactive({
      req(km_fit())
      fit <- km_fit()
      data <- km_data()$data

      p <- ggsurvplot(
        fit, data = data,
        title = input$plot_title,
        xlab = input$x_label, ylab = input$y_label,
        legend.title = input$legend_title,
        palette = onco_palette,
        size = input$line_thickness,
        break.time.by = input$time_interval,
        conf.int = input$show_ci,
        pval = input$show_pval,
        censor = input$show_censor,
        censor.size = input$censor_size,
        censor.shape = as.numeric(input$censor_shape),
        surv.median.line = if (input$show_median_lines) "hv" else "none",
        risk.table = input$show_risk,
        risk.table.height = input$risk_height,
        risk.table.y.text = !input$clean_table_y,
        ncensor.plot = FALSE,
        ggtheme = theme_oncodash(current_theme(), base_size = input$base_font_size, show_grid = input$show_grid)
      )

      # Prevent risk table from cutting off on the right edge and adjust margins
      p$plot <- p$plot + theme(plot.margin = margin(15, 35, 15, 15))
      if (input$show_risk && !is.null(p$table)) {
        p$table$coordinates$clip <- "off"
        p$table <- p$table + theme(plot.margin = margin(15, 35, 15, 15))
      }

      # Handle median labels manually on the plot if requested
      if (input$show_median_labels) {
        # ... logic for median labels ...
      }
      p
    })

    output$plot_ui <- renderUI({
      plotOutput(ns("km_plot"), height = paste0(input$plot_height, "px"), width = paste0(input$plot_width, "px"))
    })

    output$km_plot <- renderPlot({
      req(km_plot_obj())
      print(km_plot_obj())
    }, bg = "transparent")

    # --- Tables ---
    output$surv_rates <- render_gt({
      req(km_fit())
      tbl <- as.data.frame(summary(km_fit(), times = seq(0, max(km_data()$data$time), by = input$time_interval))[c("time", "n.risk", "surv", "lower", "upper", "strata")])
      tbl$surv <- round(tbl$surv * 100, 1)
      tbl$ci <- paste0("(", round(tbl$lower * 100, 1), "-", round(tbl$upper * 100, 1), ")")
      tbl %>% select(time, n.risk, surv, ci, strata) %>% gt()
    })

    output$median_table <- render_gt({
      req(km_fit())
      as.data.frame(surv_median(km_fit())) %>% gt()
    })

    output$pairwise_table <- render_gt({
      req(km_data()$stratified)
      pw <- pairwise_survdiff(km_data()$formula, data = km_data()$data)
      as.data.frame(pw$p.value) %>% gt()
    })

    # --- Global Controls Server ---
    output$dl_plt_km_main <- downloadHandler(
      filename = function() "km_plot.png",
      content = function(file) {
        res <- km_plot_obj()
        ggsave(file, plot = res, width = 10, height = 8)
      }
    )

    output$dl_tbl_surv_rates <- downloadHandler(
      filename = function() "survival_rates.csv",
      content = function(file) {
        # Reuse logic or capture output
        write.csv(as.data.frame(summary(km_fit())), file)
      }
    )

    output$dl_tbl_median <- downloadHandler(
      filename = function() "median_survival.csv",
      content = function(file) write.csv(surv_median(km_fit()), file)
    )

    output$dl_tbl_pairwise <- downloadHandler(
      filename = function() "pairwise_logrank.csv",
      content = function(file) {
        pw <- pairwise_survdiff(km_data()$formula, data = km_data()$data)
        write.csv(as.data.frame(pw$p.value), file)
      }
    )
  })
}
