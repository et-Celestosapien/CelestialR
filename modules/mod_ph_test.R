# ============================================================================
# Module: Proportional Hazards Assumption Testing (Refactored)
# ============================================================================

phTestUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "PH Assumption Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("time_var_ui")),
        uiOutput(ns("event_var_ui")),
        uiOutput(ns("event_target_ui")),
        hr(),
        uiOutput(ns("ph_vars_ui")),
        uiOutput(ns("ref_levels_ui")),
        hr(),
        downloadButton(ns("download_results"), "Download Results", class = "btn-info btn-sm")
      ),
      column(9,
        box(
          title = "Schoenfeld Residuals Test", status = "primary", width = 12,
          p("Tests whether the hazard ratio is constant over time. A p-value < 0.05 suggests violation."),
          withSpinner(verbatimTextOutput(ns("ph_test_output")), type = 6, color = "#7c3aed"),
          uiOutput(ns("ph_interpretation")),
          hr(),
          manuscript_panel(ns, "ph_main", "Results text for your manuscript")
        ),
        box(
          title = "Residual Plots", status = "info", width = 12,
          p("A non-zero slope suggests the variable's effect changes over time."),
          withSpinner(uiOutput(ns("ph_plot_ui")), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Log-Log Survival Plot", status = "warning", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          p("Parallel log(-log(S(t))) curves support the PH assumption."),
          uiOutput(ns("loglog_strata_ui")),
          plotOutput(ns("loglog_plot"), height = "400px")
        ),
        box(
          title = "Interpretation Guide", status = "info", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          tags$div(style = "padding:10px;",
            tags$h5("How to interpret:"),
            tags$ul(
              tags$li(tags$b("Global test p \u2265 0.05:"), " PH assumption holds overall. Standard Cox model is valid."),
              tags$li(tags$b("Global test p < 0.05:"), " PH assumption violated. Consider stratified Cox, time-varying coefficients, or restricted time analysis."),
              tags$li(tags$b("Individual variable p < 0.05:"), " That specific variable's effect changes over time."),
              tags$li(tags$b("Residual plot:"), " A flat loess line centered around 0 = assumption met. A visible slope = assumption violated.")
            ),
            tags$h5("Remedies for PH violation:"),
            tags$ul(
              tags$li("Stratify by the offending variable (removes it from HR estimation)"),
              tags$li("Include a time-interaction term"),
              tags$li("Use landmark analysis or restricted mean survival time (RMST)"),
              tags$li("Report results within time-restricted windows")
            )
          )
        )
      )
    )
  )
}

phTestServer <- function(id, dataset, current_theme) {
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
    output$ph_vars_ui <- renderUI({
      req(dataset())
      selectizeInput(ns("ph_vars"), "Variables for PH Test:", choices = names(dataset()), multiple = TRUE)
    })
    output$ref_levels_ui <- renderUI({
      req(dataset())
      df <- as.data.frame(dataset())
      if (length(input$ph_vars) == 0) return(NULL)
      ui_list <- list()
      for (var in input$ph_vars) {
        if (is.factor(df[[var]]) || is.character(df[[var]])) {
          lvls <- levels(as.factor(df[[var]]))
          ui_list[[var]] <- selectInput(
            ns(paste0("ref_", make.names(var))),
            paste("Reference for", var, ":"),
            choices = lvls, selected = lvls[1]
          )
        }
      }
      if (length(ui_list) > 0) tagList(hr(), h5("Reference Categories"), ui_list)
    })

    # Log-log strata selector
    output$loglog_strata_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("loglog_strata"), "Strata for Log-Log Plot:", choices = fac_cols)
    })

    # PH model
    ph_zph <- reactive({
      req(dataset(), input$time_var, input$event_var, input$event_target, input$ph_vars)
      df <- as.data.frame(dataset())
      df$time <- as.numeric(df[[input$time_var]])
      df$event <- ifelse(df[[input$event_var]] == input$event_target, 1, 0)

      for (var in input$ph_vars) {
        if (is.factor(df[[var]]) || is.character(df[[var]])) {
          df[[var]] <- as.factor(df[[var]])
          ref_val <- input[[paste0("ref_", make.names(var))]]
          if (!is.null(ref_val) && ref_val %in% levels(df[[var]])) {
            df[[var]] <- relevel(df[[var]], ref = as.character(ref_val))
          }
        }
      }

      df_sub <- df %>% select(time, event, all_of(input$ph_vars)) %>% na.omit()
      validate(need(nrow(df_sub) > 0, "No complete cases."))

      form <- as.formula(paste("Surv(time, event) ~", paste(input$ph_vars, collapse = " + ")))
      fit <- coxph(form, data = df_sub)
      cox.zph(fit)
    })

    output$ph_test_output <- renderPrint({
      req(ph_zph())
      print(ph_zph())
    })

    output$ph_interpretation <- renderUI({
      req(ph_zph())
      zph <- ph_zph()
      tbl <- zph$table
      global_p <- tbl["GLOBAL", "p"]

      var_rows <- rownames(tbl)[rownames(tbl) != "GLOBAL"]
      violated <- var_rows[tbl[var_rows, "p"] < 0.05]

      msgs <- list()
      if (global_p >= 0.05) {
        msgs[[1]] <- interpretation_box(
          paste0("The global PH test is NOT significant (p = ", format_pval(global_p),
                 "). The proportional hazards assumption is met."),
          type = "success"
        )
      } else {
        msgs[[1]] <- interpretation_box(
          paste0("The global PH test IS significant (p = ", format_pval(global_p),
                 "). PH assumption VIOLATED for: ", paste(violated, collapse = ", ")),
          type = "danger"
        )
      }
      tagList(msgs)
    })

    # Combined Schoenfeld Residual Plot
    ph_plot_obj <- reactive({
      req(ph_zph())
      zph <- ph_zph()
      plots <- ggcoxzph(zph, ggtheme = theme_oncodash(theme = current_theme()))
      
      # plots is a list of ggplot objects. Use patchwork to wrap them.
      if (length(plots) > 0) {
        patchwork::wrap_plots(plots, ncol = 1)
      } else {
        NULL
      }
    })

    output$ph_plot_ui <- renderUI({
      req(ph_zph())
      n_plots <- nrow(ph_zph()$table) - 1
      plot_height <- max(400, n_plots * 300)
      plotOutput(ns("ph_plot"), height = paste0(plot_height, "px"))
    })

    output$ph_plot <- renderPlot({
      req(ph_plot_obj())
      ph_plot_obj()
    })

    # Log-log plot reactive
    loglog_plot_obj <- reactive({
      req(dataset(), input$time_var, input$event_var, input$event_target, input$loglog_strata)
      df <- as.data.frame(dataset())
      df$time <- as.numeric(df[[input$time_var]])
      df$event <- ifelse(df[[input$event_var]] == input$event_target, 1, 0)
      df$strata <- as.factor(df[[input$loglog_strata]])
      df <- df[complete.cases(df[, c("time", "event", "strata")]), ]

      fit <- surv_fit(Surv(time, event) ~ strata, data = df)
      ggsurvplot(fit, data = df, fun = "cloglog",
                 palette = onco_palette,
                 title = "Log(-Log(S(t))) vs Log(Time)",
                 xlab = "Log(Time)", ylab = "Log(-Log(S(t)))",
                 legend.title = input$loglog_strata,
                 ggtheme = theme_oncodash(theme = current_theme()))
    })

    output$loglog_plot <- renderPlot({
      req(loglog_plot_obj())
      loglog_plot_obj()
    })

    # Download
    output$download_results <- downloadHandler(
      filename = function() "ph_test_results.txt",
      content = function(file) {
        capture.output(print(ph_zph()), file = file)
      }
    )

    bind_manuscript_panel(output, "ph_main", reactive({
      req(ph_zph())
      ph_manuscript(ph_zph())
    }), "ph_test_manuscript.txt")
  })
}
