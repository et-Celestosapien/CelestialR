# ============================================================================
# Module: Binary Logistic Regression
# ============================================================================

logisticUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Logistic Regression Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("outcome_ui")),
        uiOutput(ns("outcome_event_ui")),
        hr(),
        uiOutput(ns("uni_vars_ui")),
        uiOutput(ns("multi_vars_ui")),
        uiOutput(ns("ref_levels_ui")),
        hr(),
        h5("Options"),
        checkboxInput(ns("show_forest"), "Show Forest Plot", TRUE),
        checkboxInput(ns("show_roc"), "Show ROC Curve", TRUE),
        checkboxInput(ns("show_classification"), "Show Classification Table", TRUE),
        checkboxInput(ns("show_gof"), "Show Goodness-of-Fit", TRUE),
        checkboxInput(ns("show_vif"), "Check Multicollinearity", FALSE),
        hr(),
        downloadButton(ns("download_uni"), "Download Univariate", class = "btn-info btn-sm"),
        downloadButton(ns("download_multi"), "Download Multivariate", class = "btn-info btn-sm")
      ),
      column(9,
        box(
          title = "Univariate Logistic Regression", status = "primary", width = 12,
          withSpinner(gt_output(ns("uni_table")), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Multivariate Logistic Regression", status = "primary", width = 12,
          withSpinner(gt_output(ns("multi_table")), type = 6, color = "#7c3aed"),
          conditionalPanel(
            condition = sprintf("input['%s'] == true", ns("show_gof")),
            hr(),
            h4("Model Summary"),
            gt_output(ns("model_summary_table")),
            gt_output(ns("hosmer_table")),
            uiOutput(ns("gof_interpretation"))
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_forest")),
          box(
            title = "Forest Plot — Odds Ratios", status = "info", width = 12,
            uiOutput(ns("forest_plot_ui"))
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_roc")),
          box(
            title = "ROC Curve", status = "success", width = 12,
            plotOutput(ns("roc_plot"), height = "400px"),
            uiOutput(ns("roc_interpretation"))
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_classification")),
          box(
            title = "Classification Table", status = "warning", width = 12,
            gt_output(ns("classification_table")),
            gt_output(ns("performance_metrics"))
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_vif")),
          box(
            title = "Multicollinearity (VIF)", status = "info", width = 12,
            gt_output(ns("vif_table"))
          )
        )
      )
    )
  )
}

logisticServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # --- UI ---
    output$outcome_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("outcome_var"), "Outcome Variable (Binary):", choices = fac_cols)
    })

    output$outcome_event_ui <- renderUI({
      req(dataset(), input$outcome_var)
      df <- dataset()
      vals <- unique(na.omit(df[[input$outcome_var]]))
      selectInput(ns("outcome_event"), "Event Value:", choices = vals)
    })

    output$uni_vars_ui <- renderUI({
      req(dataset())
      selectizeInput(ns("uni_vars"), "Univariate Predictors:",
                     choices = names(dataset()), multiple = TRUE)
    })

    output$multi_vars_ui <- renderUI({
      req(dataset())
      selectizeInput(ns("multi_vars"), "Multivariate Predictors:",
                     choices = names(dataset()), multiple = TRUE)
    })

    output$ref_levels_ui <- renderUI({
      req(dataset())
      df <- as.data.frame(dataset())
      all_vars <- unique(c(input$uni_vars, input$multi_vars))
      if (length(all_vars) == 0) return(NULL)

      ui_list <- list()
      for (var in all_vars) {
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

    # --- Prepared data ---
    lr_data <- reactive({
      req(dataset(), input$outcome_var, input$outcome_event)
      df <- as.data.frame(dataset())
      df$outcome <- ifelse(df[[input$outcome_var]] == input$outcome_event, 1, 0)

      all_vars <- unique(c(input$uni_vars, input$multi_vars))
      for (var in all_vars) {
        if (is.factor(df[[var]]) || is.character(df[[var]])) {
          df[[var]] <- as.factor(df[[var]])
          ref_val <- input[[paste0("ref_", make.names(var))]]
          if (!is.null(ref_val) && ref_val %in% levels(df[[var]])) {
            df[[var]] <- relevel(df[[var]], ref = as.character(ref_val))
          }
        }
      }
      df
    })

    # --- Univariate ---
    output$uni_table <- render_gt({
      req(input$uni_vars)
      df <- lr_data()
      df_sub <- df %>% select(outcome, all_of(input$uni_vars)) %>% na.omit()

      tryCatch({
        tbl_uvregression(
          data = df_sub,
          method = glm,
          y = outcome,
          method.args = list(family = binomial),
          exponentiate = TRUE,
          pvalue_fun = function(x) style_pvalue(x, digits = 3)
        ) %>%
          bold_p() %>%
          as_gt()
      }, error = function(e) {
        data.frame(Error = e$message) %>% gt()
      })
    })

    # --- Multivariate ---
    multi_fit <- reactive({
      req(input$multi_vars)
      df <- lr_data()
      df_sub <- df %>% select(outcome, all_of(input$multi_vars)) %>% na.omit()

      form <- as.formula(paste("outcome ~", paste(input$multi_vars, collapse = " + ")))
      glm(form, data = df_sub, family = binomial)
    })

    output$multi_table <- render_gt({
      req(multi_fit())
      tryCatch({
        tbl_regression(multi_fit(), exponentiate = TRUE) %>%
          bold_p() %>%
          as_gt()
      }, error = function(e) data.frame(Error = e$message) %>% gt())
    })

    # --- Model Summary ---
    output$model_summary_table <- render_gt({
      req(multi_fit())
      fit <- multi_fit()

      null_dev <- fit$null.deviance
      res_dev <- fit$deviance
      n <- nobs(fit)

      cox_snell <- 1 - exp((res_dev - null_dev) / n)
      nagelkerke <- cox_snell / (1 - exp(-null_dev / n))

      data.frame(
        Metric = c("Null Deviance", "Residual Deviance", "AIC",
                    "Cox-Snell R\u00B2", "Nagelkerke R\u00B2"),
        Value = c(round(null_dev, 2), round(res_dev, 2), round(AIC(fit), 2),
                  round(cox_snell, 3), round(nagelkerke, 3))
      ) %>%
        gt() %>%
        tab_header(title = "Model Summary") %>%
        tab_options(table.width = pct(60))
    })

    # --- Hosmer-Lemeshow ---
    output$hosmer_table <- render_gt({
      req(multi_fit())
      tryCatch({
        fit <- multi_fit()
        pred <- fitted(fit)
        obs <- fit$model$outcome

        # Simple HL test implementation
        groups <- cut(pred, breaks = quantile(pred, probs = seq(0, 1, 0.1)), include.lowest = TRUE)
        hl_df <- data.frame(pred = pred, obs = obs, group = groups) %>%
          group_by(group) %>%
          summarise(
            N = n(),
            Observed = sum(obs),
            Expected = round(sum(pred), 1),
            .groups = "drop"
          )

        hl_chi <- sum((hl_df$Observed - hl_df$Expected)^2 /
                       (hl_df$Expected * (1 - hl_df$Expected / hl_df$N)), na.rm = TRUE)
        hl_df_stat <- max(0, nrow(hl_df) - 2)
        hl_p <- 1 - pchisq(hl_chi, df = hl_df_stat)

        data.frame(
          Test = "Hosmer-Lemeshow",
          Chi_square = round(hl_chi, 3),
          df = hl_df_stat,
          p_value = format_pval(hl_p)
        ) %>%
          gt() %>%
          tab_header(title = "Hosmer-Lemeshow Goodness-of-Fit") %>%
          tab_options(table.width = pct(60))
      }, error = function(e) {
        data.frame(Note = "Hosmer-Lemeshow test could not be computed.") %>% gt()
      })
    })

    output$gof_interpretation <- renderUI({
      req(multi_fit())
      fit <- multi_fit()
      null_dev <- fit$null.deviance
      res_dev <- fit$deviance
      n <- nobs(fit)
      nagelkerke <- (1 - exp((res_dev - null_dev) / n)) / (1 - exp(-null_dev / n))

      interpretation_box(
        paste0("Nagelkerke R\u00B2 = ", round(nagelkerke, 3),
               ". The model explains approximately ", round(nagelkerke * 100, 1),
               "% of the variance in the outcome."),
        type = if (nagelkerke > 0.2) "success" else "info"
      )
    })

    # --- Forest Plot ---
    output$forest_plot_ui <- renderUI({
      req(multi_fit())
      n_vars <- length(input$multi_vars)
      h <- max(400, n_vars * 80)
      plotOutput(ns("forest_plot"), height = paste0(h, "px"))
    })

    output$forest_plot <- renderPlot({
      req(multi_fit())
      tryCatch({
        custom_forest_plot(multi_fit(), title_text = "Odds Ratios", exponentiate = TRUE)
      }, error = function(e) {
        plot.new()
        title(main = paste("Forest plot error:", e$message))
      })
    })

    # --- ROC Curve ---
    output$roc_plot <- renderPlot({
      req(multi_fit(), pkg_available("pROC"))
      fit <- multi_fit()
      pred <- fitted(fit)
      obs <- fit$model$outcome

      roc_obj <- pROC::roc(obs, pred, quiet = TRUE)
      auc_val <- round(pROC::auc(roc_obj), 3)
      ci_auc <- round(as.numeric(pROC::ci.auc(roc_obj)), 3)

      # Youden's index for optimal cutoff
      coords <- pROC::coords(roc_obj, "best", ret = c("threshold", "sensitivity", "specificity"))

      roc_df <- data.frame(
        Sensitivity = roc_obj$sensitivities,
        Specificity = 1 - roc_obj$specificities
      )

      ggplot(roc_df, aes(x = Specificity, y = Sensitivity)) +
        geom_line(color = "#7c3aed", linewidth = 1.2) +
        geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#9ca3af") +
        geom_point(aes(x = 1 - coords$specificity, y = coords$sensitivity),
                   color = "#ef4444", size = 4) +
        annotate("text",
                 x = 0.6, y = 0.25,
                 label = paste0("AUC = ", auc_val,
                               "\n95% CI: ", ci_auc[1], " – ", ci_auc[3],
                               "\nOptimal cutoff: ", round(coords$threshold, 3)),
                 size = 4.5, fontface = "bold", color = "#1f2937",
                 hjust = 0) +
        labs(title = "ROC Curve",
             x = "1 - Specificity (False Positive Rate)",
             y = "Sensitivity (True Positive Rate)") +
        theme_oncodash() +
        coord_equal()
    })

    output$roc_interpretation <- renderUI({
      req(multi_fit(), pkg_available("pROC"))
      fit <- multi_fit()
      pred <- fitted(fit)
      obs <- fit$model$outcome
      roc_obj <- pROC::roc(obs, pred, quiet = TRUE)
      auc_val <- pROC::auc(roc_obj)

      quality <- if (auc_val >= 0.9) "excellent"
                 else if (auc_val >= 0.8) "good"
                 else if (auc_val >= 0.7) "acceptable"
                 else if (auc_val >= 0.6) "poor"
                 else "failing"

      interpretation_box(
        paste0("The model has ", quality, " discriminative ability (AUC = ",
               round(auc_val, 3), "). ",
               if (auc_val >= 0.7) "The model can adequately distinguish between events and non-events."
               else "Consider adding more predictors or reassessing variable selection."),
        type = if (auc_val >= 0.7) "success" else "warning"
      )
    })

    # --- Classification Table ---
    output$classification_table <- render_gt({
      req(multi_fit())
      fit <- multi_fit()
      pred_prob <- fitted(fit)
      obs <- fit$model$outcome
      pred_class <- ifelse(pred_prob >= 0.5, 1, 0)

      cm <- table(Predicted = pred_class, Observed = obs)
      cm_df <- as.data.frame.matrix(cm)
      cm_df$Predicted <- rownames(cm_df)
      cm_df <- cm_df[, c("Predicted", setdiff(names(cm_df), "Predicted"))]

      cm_df %>%
        gt() %>%
        tab_header(title = "Classification Table (cutoff = 0.5)") %>%
        tab_options(table.width = pct(50))
    })

    output$performance_metrics <- render_gt({
      req(multi_fit())
      fit <- multi_fit()
      pred_prob <- fitted(fit)
      obs <- fit$model$outcome
      pred_class <- ifelse(pred_prob >= 0.5, 1, 0)

      tp <- sum(pred_class == 1 & obs == 1)
      tn <- sum(pred_class == 0 & obs == 0)
      fp <- sum(pred_class == 1 & obs == 0)
      fn <- sum(pred_class == 0 & obs == 1)

      data.frame(
        Metric = c("Sensitivity (Recall)", "Specificity", "PPV (Precision)",
                    "NPV", "Accuracy", "F1 Score"),
        Value = round(c(
          tp / (tp + fn),
          tn / (tn + fp),
          tp / (tp + fp),
          tn / (tn + fn),
          (tp + tn) / (tp + tn + fp + fn),
          2 * tp / (2 * tp + fp + fn)
        ), 3)
      ) %>%
        gt() %>%
        tab_header(title = "Performance Metrics") %>%
        tab_options(table.width = pct(50))
    })

    # --- VIF ---
    output$vif_table <- render_gt({
      req(multi_fit(), input$show_vif, length(input$multi_vars) >= 2)

      tryCatch({
        vif_res <- car::vif(multi_fit())
        if (is.matrix(vif_res)) {
          vif_df <- as.data.frame(vif_res)
          vif_df$Variable <- rownames(vif_df)
          vif_df$VIF <- (vif_df$`GVIF^(1/(2*Df))`)^2
          res_df <- vif_df %>% select(Variable, Df, GVIF, VIF)
        } else {
          res_df <- data.frame(Variable = names(vif_res), VIF = unname(vif_res))
        }

        res_df <- res_df %>%
          mutate(Interpretation = case_when(
            VIF < 2 ~ "No issue",
            VIF >= 2 & VIF <= 5 ~ "Mild correlation",
            VIF > 5 & VIF <= 10 ~ "Problematic",
            VIF > 10 ~ "Serious collinearity"
          ))

        res_df %>%
          gt() %>%
          fmt_number(columns = any_of(c("GVIF", "VIF")), decimals = 2) %>%
          tab_style(style = cell_fill(color = "#d4edda"),
                    locations = cells_body(columns = Interpretation, rows = Interpretation == "No issue")) %>%
          tab_style(style = cell_fill(color = "#fff3cd"),
                    locations = cells_body(columns = Interpretation, rows = Interpretation == "Mild correlation")) %>%
          tab_style(style = cell_fill(color = "#ffeeba"),
                    locations = cells_body(columns = Interpretation, rows = Interpretation == "Problematic")) %>%
          tab_style(style = cell_fill(color = "#f8d7da"),
                    locations = cells_body(columns = Interpretation, rows = Interpretation == "Serious collinearity")) %>%
          tab_header(title = "Variance Inflation Factor") %>%
          tab_options(table.width = pct(70))
      }, error = function(e) {
        data.frame(Error = e$message) %>% gt()
      })
    })

    # Downloads
    output$download_uni <- downloadHandler(
      filename = function() "logistic_univariate.csv",
      content = function(file) {
        df <- lr_data()
        df_sub <- df %>% select(outcome, all_of(input$uni_vars)) %>% na.omit()
        results <- lapply(input$uni_vars, function(v) {
          form <- as.formula(paste("outcome ~", v))
          fit <- glm(form, data = df_sub, family = binomial)
          broom::tidy(fit, exponentiate = TRUE, conf.int = TRUE)
        })
        write.csv(do.call(rbind, results), file, row.names = FALSE)
      }
    )

    output$download_multi <- downloadHandler(
      filename = function() "logistic_multivariate.csv",
      content = function(file) {
        res <- broom::tidy(multi_fit(), exponentiate = TRUE, conf.int = TRUE)
        write.csv(res, file, row.names = FALSE)
      }
    )
  })
}
