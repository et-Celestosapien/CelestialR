# ============================================================================
# Module: Landmark Analysis (Refactored)
# ============================================================================

library(shiny)
library(shinydashboard)
library(survival)
library(survminer)
library(gt)

landmarkUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Landmark Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("time_var_ui")),
        uiOutput(ns("event_var_ui")),
        uiOutput(ns("event_target_ui")),
        hr(),
        numericInput(ns("landmark_time"), "Landmark Time (months):", value = 6, min = 0, step = 1),
        uiOutput(ns("strata_ui")),
        hr(),
        tags$small(class = "text-muted",
          "Landmark analysis excludes patients who had events before the landmark time, ",
          "avoiding immortal time bias. Only patients alive at the landmark are included."
        ),
        analysis_controls(ns)
      ),
      column(9,
        box(
          title = "Landmark Summary", status = "info", width = 12,
          uiOutput(ns("summary_box"))
        ),
        box(
          title = "Landmark Kaplan-Meier", status = "primary", width = 12,
          plot_controls(ns, "lm_km", "KM Plot"),
          withSpinner(plotOutput(ns("landmark_km"), height = "500px"), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Landmark Cox Regression", status = "success", width = 12,
          collapsible = TRUE,
          table_controls(ns, "lm_cox"),
          div(id = ns("cont_lm_cox"),
            withSpinner(gt_output(ns("landmark_cox")), type = 6, color = "#7c3aed")
          ),
          hr(),
          manuscript_panel(ns, "lm_main", "Results text for your manuscript")
        ),
        box(
          title = "Interpretation", status = "info", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          tags$div(style = "padding:10px;",
            tags$h5("Why Landmark Analysis?"),
            tags$ul(
              tags$li(tags$b("Immortal time bias:"), " When a treatment/exposure is defined by something that happens after baseline, patients who survive long enough to receive it appear 'immortal' during that period."),
              tags$li(tags$b("Solution:"), " Set a landmark time. Exclude early events. Analyze only from the landmark forward."),
              tags$li(tags$b("Example:"), " Comparing outcomes by response status at 3 months — only patients alive at 3 months are eligible."),
              tags$li(tags$b("Limitation:"), " Choice of landmark time is subjective and results may vary.")
            )
          )
        )
      )
    )
  )
}

landmarkServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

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
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("strata_var"), "Stratification Variable:",
                  choices = c("None", fac_cols))
    })

    # --- Reset Logic ---
    observeEvent(input$reset_module, {
      updateNumericInput(session, "landmark_time", value = 6)
      updateSelectInput(session, "strata_var", selected = "None")
    })

    # --- Landmark data ---
    lm_data <- reactive({
      req(dataset(), input$time_var, input$event_var, input$event_target, input$landmark_time)
      df <- as.data.frame(dataset())
      df$time <- as.numeric(df[[input$time_var]])
      df$event <- ifelse(df[[input$event_var]] == input$event_target, 1, 0)

      lm_time <- input$landmark_time
      n_total <- nrow(df)

      df_lm <- df[df$time > lm_time | (df$time >= lm_time & df$event == 0), ]
      df_lm$time_from_lm <- df_lm$time - lm_time

      n_excluded <- n_total - nrow(df_lm)
      list(data = df_lm, n_total = n_total, n_included = nrow(df_lm),
           n_excluded = n_excluded, lm_time = lm_time)
    }) %>% bindEvent(input$run_analysis)

    output$summary_box <- renderUI({
      req(lm_data())
      ld <- lm_data()
      interpretation_box(
        paste0(
          "Landmark at ", ld$lm_time, " months: ",
          ld$n_included, " of ", ld$n_total, " patients included (",
          ld$n_excluded, " excluded due to events before landmark)."
        ),
        type = if (ld$n_included < 10) "warning" else "info"
      )
    })

    # --- Plotting ---
    lm_plot_obj <- reactive({
      req(lm_data())
      df <- lm_data()$data
      form <- if (input$strata_var == "None") {
        as.formula("Surv(time_from_lm, event) ~ 1")
      } else {
        as.formula(paste("Surv(time_from_lm, event) ~", input$strata_var))
      }
      fit <- surv_fit(form, data = df)
      ggsurvplot(fit, data = df, pval = TRUE, palette = onco_palette,
                 ggtheme = theme_oncodash(current_theme()))
    })

    output$landmark_km <- renderPlot({
      req(lm_plot_obj())
      lm_plot_obj()
    })

    lm_cox_fit <- reactive({
      req(lm_data())
      df <- lm_data()$data
      form <- if (input$strata_var == "None") {
        as.formula("Surv(time_from_lm, event) ~ 1")
      } else {
        as.formula(paste("Surv(time_from_lm, event) ~", input$strata_var))
      }
      tryCatch(coxph(form, data = df), error = function(e) NULL)
    })

    lm_km_fit <- reactive({
      req(lm_data())
      df <- lm_data()$data
      form <- if (input$strata_var == "None") {
        as.formula("Surv(time_from_lm, event) ~ 1")
      } else {
        as.formula(paste("Surv(time_from_lm, event) ~", input$strata_var))
      }
      surv_fit(form, data = df)
    })

    # --- Regression ---
    output$landmark_cox <- render_gt({
      req(lm_cox_fit())
      as.data.frame(broom::tidy(lm_cox_fit(), exponentiate = TRUE)) %>% gt()
    })

    # --- Export Handlers ---
    output$dl_plt_lm_km <- downloadHandler(
      filename = function() "landmark_km.png",
      content = function(file) ggsave(file, lm_plot_obj(), width = 10, height = 8)
    )

    output$dl_tbl_lm_cox <- downloadHandler(
      filename = function() "landmark_cox.csv",
      content = function(file) {
        # Exporting data used in the analysis
        write.csv(lm_data()$data, file)
      }
    )

    lm_manuscript_text <- reactive({
      req(lm_data())
      landmark_manuscript(
        lm_data = lm_data(),
        strata_var = input$strata_var %||% "None",
        cox_fit = if (input$strata_var != "None") lm_cox_fit() else NULL,
        km_fit = if (input$strata_var != "None") lm_km_fit() else NULL
      )
    }) %>% bindEvent(input$run_analysis, ignoreNULL = FALSE)

    bind_manuscript_panel(output, "lm_main", lm_manuscript_text, "landmark_manuscript.txt")
  })
}
