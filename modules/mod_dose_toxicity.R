# ============================================================================
# Module: Dose-Toxicity Correlation
# ============================================================================

doseToxicityUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Dose-Toxicity Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("dose_var_ui")),
        uiOutput(ns("tox_var_ui")),
        uiOutput(ns("tox_event_ui")),
        hr(),
        tags$small(class = "text-muted",
          "Select the grade value(s) that represent a clinically meaningful ",
          "toxicity event (e.g., Grade 3, 4, 5)."
        ),
        analysis_controls(ns)
      ),
      column(9,
        box(
          title = "Dose-Toxicity Correlation", status = "primary", width = 12,
          table_controls(ns, "dt_cor"),
          div(id = ns("cont_dt_cor"),
            withSpinner(gt_output(ns("cor_table")), type = 6, color = "#7c3aed")
          ),
          hr(),
          plot_controls(ns, "dt_scatter", "Dose vs. Toxicity Plot"),
          withSpinner(plotOutput(ns("scatter_plot"), height = "400px"), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Logistic Dose-Toxicity Model", status = "success", width = 12,
          table_controls(ns, "dt_model"),
          div(id = ns("cont_dt_model"),
            withSpinner(gt_output(ns("model_table")), type = 6, color = "#7c3aed")
          ),
          hr(),
          plot_controls(ns, "dt_curve", "Dose-Response Curve"),
          withSpinner(plotOutput(ns("curve_plot"), height = "400px"), type = 6, color = "#7c3aed"),
          uiOutput(ns("td50_box"))
        ),
        box(
          title = "ROC / Optimal Dose Cutpoint", status = "info", width = 12,
          withSpinner(plotOutput(ns("roc_plot"), height = "400px"), type = 6, color = "#7c3aed"),
          uiOutput(ns("roc_interpretation"))
        ),
        box(
          title = "Manuscript Results", status = "success", width = 12,
          manuscript_panel(ns, "dt_main", "Results text for your manuscript")
        )
      )
    )
  )
}

doseToxicityServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$dose_var_ui <- renderUI({
      req(dataset())
      selectInput(ns("dose_var"), "Dose Variable:", choices = get_numeric_cols(dataset()))
    })
    output$tox_var_ui <- renderUI({
      req(dataset())
      selectInput(ns("tox_var"), "Toxicity/AE Grade Variable:", choices = names(dataset()))
    })
    output$tox_event_ui <- renderUI({
      req(dataset(), input$tox_var)
      vals <- unique(na.omit(dataset()[[input$tox_var]]))
      selectizeInput(ns("tox_event"), "Toxicity Event Value(s):", choices = vals, multiple = TRUE)
    })

    dt_data <- reactive({
      req(dataset(), input$dose_var, input$tox_var, input$tox_event)
      df <- as.data.frame(dataset())
      df$dose <- as.numeric(df[[input$dose_var]])
      tox_raw <- df[[input$tox_var]]
      df$tox_binary <- ifelse(is.na(tox_raw), NA_real_, ifelse(tox_raw %in% input$tox_event, 1, 0))
      df[complete.cases(df[, c("dose", "tox_binary")]), ]
    }) %>% bindEvent(input$run_analysis)

    cor_result <- reactive({
      req(dt_data())
      tryCatch(
        cor.test(dt_data()$dose, dt_data()$tox_binary, method = "spearman"),
        error = function(e) NULL
      )
    })

    dt_fit <- reactive({
      req(dt_data())
      df <- dt_data()
      validate(need(length(unique(df$tox_binary)) == 2, "Need both toxicity and non-toxicity cases to fit a model."))
      tryCatch(
        glm(tox_binary ~ dose, data = df, family = binomial),
        error = function(e) {
          showNotification(paste("Dose-toxicity model failed:", e$message), type = "error")
          NULL
        }
      )
    })

    output$cor_table <- render_gt({
      req(cor_result())
      cr <- cor_result()
      data.frame(
        Statistic = "Spearman's rho",
        Estimate = round(unname(cr$estimate), 3),
        p_value = format_pval(cr$p.value)
      ) %>% gt() %>% tab_header(title = "Dose-Toxicity Correlation")
    })

    output$scatter_plot <- renderPlot({
      req(dt_data())
      df <- dt_data()
      ggplot(df, aes(x = dose, y = factor(tox_binary, labels = c("No Event", "Event")))) +
        geom_jitter(height = 0.1, alpha = 0.6, color = "#7c3aed") +
        labs(x = input$dose_var, y = "Toxicity", title = "Dose vs. Toxicity Event") +
        theme_celestial(current_theme())
    })

    output$model_table <- render_gt({
      req(dt_fit())
      require_packages_ui(c("gtsummary", "broom.helpers"))
      tbl_regression(dt_fit(), exponentiate = TRUE) %>% bold_p() %>% as_gt()
    })

    output$curve_plot <- renderPlot({
      req(dt_fit(), dt_data())
      fit <- dt_fit()
      df <- dt_data()
      grid <- data.frame(dose = seq(min(df$dose), max(df$dose), length.out = 200))
      grid$prob <- predict(fit, newdata = grid, type = "response")
      td50 <- td50_from_glm(fit)

      p <- ggplot(grid, aes(x = dose, y = prob)) +
        geom_line(color = "#7c3aed", linewidth = 1.2) +
        labs(x = input$dose_var, y = "Predicted Probability of Toxicity",
             title = "Dose-Response (NTCP-style) Curve") +
        ylim(0, 1) +
        theme_celestial(current_theme())
      if (!is.na(td50) && td50 >= min(df$dose) && td50 <= max(df$dose)) {
        p <- p + geom_vline(xintercept = td50, linetype = "dashed", color = "#ef4444") +
          annotate("text", x = td50, y = 0.55, label = paste0("TD50 = ", round(td50, 1)),
                   color = "#ef4444", fontface = "bold", hjust = -0.1)
      }
      p
    })

    output$td50_box <- renderUI({
      req(dt_fit())
      td50 <- td50_from_glm(dt_fit())
      if (is.na(td50)) return(NULL)
      interpretation_box(
        paste0("TD50 (dose associated with 50% predicted toxicity probability) = ", round(td50, 1), "."),
        type = "info"
      )
    })

    output$roc_plot <- renderPlot({
      req(dt_fit())
      require_packages_ui("pROC")
      fit <- dt_fit()
      pred <- fitted(fit)
      obs <- fit$model$tox_binary
      roc_obj <- pROC::roc(obs, pred, quiet = TRUE)
      auc_val <- round(pROC::auc(roc_obj), 3)
      coords <- pROC::coords(roc_obj, "best", ret = c("threshold", "sensitivity", "specificity"))

      roc_df <- data.frame(
        Sensitivity = roc_obj$sensitivities,
        Specificity = 1 - roc_obj$specificities
      )
      ggplot(roc_df, aes(x = Specificity, y = Sensitivity)) +
        geom_line(color = "#7c3aed", linewidth = 1.2) +
        geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#9ca3af") +
        geom_point(aes(x = 1 - coords$specificity, y = coords$sensitivity), color = "#ef4444", size = 4) +
        annotate("text", x = 0.6, y = 0.2,
                 label = paste0("AUC = ", auc_val), size = 4.5, fontface = "bold", hjust = 0) +
        labs(title = "ROC Curve", x = "1 - Specificity", y = "Sensitivity") +
        theme_celestial(current_theme()) + coord_equal()
    })

    output$roc_interpretation <- renderUI({
      req(dt_fit())
      require_packages_ui("pROC")
      fit <- dt_fit()
      pred <- fitted(fit)
      obs <- fit$model$tox_binary
      roc_obj <- pROC::roc(obs, pred, quiet = TRUE)
      coords <- pROC::coords(roc_obj, "best", ret = c("threshold", "sensitivity", "specificity"))
      interpretation_box(
        paste0("Optimal ", input$dose_var, " cutpoint (Youden's index) = ", round(coords$threshold, 2),
               " (sensitivity = ", round(coords$sensitivity, 2), ", specificity = ", round(coords$specificity, 2), ")."),
        type = "success"
      )
    })

    output$dl_tbl_dt_cor <- downloadHandler(
      filename = function() "dose_toxicity_correlation.csv",
      content = function(file) {
        req(cor_result())
        cr <- cor_result()
        write.csv(data.frame(Statistic = "Spearman rho", Estimate = unname(cr$estimate), p_value = cr$p.value), file, row.names = FALSE)
      }
    )

    output$dl_tbl_dt_model <- downloadHandler(
      filename = function() "dose_toxicity_model.csv",
      content = function(file) {
        req(dt_fit())
        write.csv(broom::tidy(dt_fit(), exponentiate = TRUE, conf.int = TRUE), file, row.names = FALSE)
      }
    )

    output$dl_plt_dt_scatter <- downloadHandler(
      filename = function() "dose_toxicity_scatter.png",
      content = function(file) {
        req(dt_data())
        df <- dt_data()
        p <- ggplot(df, aes(x = dose, y = factor(tox_binary, labels = c("No Event", "Event")))) +
          geom_jitter(height = 0.1, alpha = 0.6, color = "#7c3aed") +
          labs(x = input$dose_var, y = "Toxicity") + theme_celestial(current_theme())
        ggsave(file, p, width = 8, height = 6)
      }
    )

    output$dl_plt_dt_curve <- downloadHandler(
      filename = function() "dose_response_curve.png",
      content = function(file) {
        req(dt_fit(), dt_data())
        fit <- dt_fit()
        df <- dt_data()
        grid <- data.frame(dose = seq(min(df$dose), max(df$dose), length.out = 200))
        grid$prob <- predict(fit, newdata = grid, type = "response")
        p <- ggplot(grid, aes(x = dose, y = prob)) +
          geom_line(color = "#7c3aed", linewidth = 1.2) +
          labs(x = input$dose_var, y = "Predicted Probability of Toxicity") +
          ylim(0, 1) + theme_celestial(current_theme())
        ggsave(file, p, width = 8, height = 6)
      }
    )

    dt_manuscript_text <- reactive({
      req(dt_data())
      dose_toxicity_manuscript(
        cor_result = cor_result(),
        fit = dt_fit(),
        td50 = if (!is.null(dt_fit())) td50_from_glm(dt_fit()) else NA_real_,
        dose_var = input$dose_var,
        tox_var = input$tox_var,
        n = nrow(dt_data())
      )
    }) %>% bindEvent(input$run_analysis, ignoreNULL = FALSE)

    bind_manuscript_panel(output, "dt_main", dt_manuscript_text, "dose_toxicity_manuscript.txt")
  })
}
