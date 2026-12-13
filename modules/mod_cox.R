# ============================================================================
# Module: Cox Proportional Hazards Regression (Refactored)
# ============================================================================

library(shiny)
library(shinydashboard)
library(survival)
library(gt)
library(dplyr)

coxUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Cox Regression Settings", status = "primary", solidHeader = TRUE, width = 3,
        h5("Survival Variables"),
        survivalVarsUI(ns),
        uiOutput(ns("use_psm_ui")),
        hr(),
        uiOutput(ns("uni_vars_ui")),
        uiOutput(ns("multi_vars_ui")),
        uiOutput(ns("ref_levels_ui")),
        hr(),
        h5("Options"),
        checkboxInput(ns("show_uni_forest"), "Univariate Forest Plots", FALSE),
        checkboxInput(ns("show_multi_forest"), "Multivariate Forest Plot", FALSE),
        checkboxInput(ns("show_vif"), "Multicollinearity (VIF)", FALSE),
        checkboxInput(ns("show_concordance"), "Concordance Index", TRUE),
        analysis_controls(ns)
      ),
      column(9,
        box(
          title = "Univariate Cox Regression", status = "primary", width = 12,
          p("Each variable tested independently against the survival outcome."),
          table_controls(ns, "cox_uni"),
          div(id = ns("cont_cox_uni"),
            withSpinner(gt_output(ns("uni_table")), type = 6, color = "#7c3aed")
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_uni_forest")),
          box(
            title = "Univariate Forest Plots", width = 12,
            uiOutput(ns("uni_forest_ui"))
          )
        ),
        box(
          title = "Multivariate Cox Regression", status = "primary", width = 12,
          p("All selected variables in a single model."),
          table_controls(ns, "cox_multi"),
          div(id = ns("cont_cox_multi"),
            withSpinner(gt_output(ns("multi_table")), type = 6, color = "#7c3aed")
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == true", ns("show_concordance")),
            table_controls(ns, "concordance"),
            div(id = ns("cont_concordance"),
              gt_output(ns("concordance_table"))
            )
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_multi_forest")),
          box(
            title = "Multivariate Forest Plot", width = 12,
            plot_controls(ns, "cox_forest", "Multivariate Forest"),
            withSpinner(plotOutput(ns("multi_forest"), height = "500px"),
                        type = 6, color = "#7c3aed")
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_vif")),
          box(
            title = "Collinearity Diagnostics (VIF)", status = "warning", width = 12,
            table_controls(ns, "vif"),
            div(id = ns("cont_vif"),
              gt_output(ns("vif_table"))
            )
          )
        ),
        box(
          title = "Manuscript Results", status = "success", width = 12,
          manuscript_panel(ns, "cox_main", "Results text for your manuscript")
        )
      )
    )
  )
}

coxServer <- function(id, dataset, current_theme, psm_store = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # --- Dynamic UI ---
    register_survival_vars(input, output, session, dataset)
    output$use_psm_ui <- psm_toggle_ui(ns, psm_store)
    output$uni_vars_ui <- renderUI({
      req(dataset())
      selectizeInput(ns("uni_vars"), "Univariate Variables:",
                     choices = names(dataset()), multiple = TRUE)
    })
    output$multi_vars_ui <- renderUI({
      req(dataset())
      selectizeInput(ns("multi_vars"), "Multivariate Variables:",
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

    # --- Reset Logic ---
    observeEvent(input$reset_module, {
      updateSelectizeInput(session, "uni_vars", selected = character(0))
      updateSelectizeInput(session, "multi_vars", selected = character(0))
    })

    # --- Prepared data ---
    cox_df <- reactive({
      req(dataset(), input$time_var, input$event_var, input$event_target)
      src <- resolve_analysis_dataset(dataset, psm_store, input$use_psm)
      df <- as.data.frame(src$data)
      df$time <- as.numeric(df[[input$time_var]])
      df$event <- ifelse(df[[input$event_var]] == input$event_target, 1, 0)

      all_vars <- unique(c(input$uni_vars, input$multi_vars))
      df <- apply_releveling(df, all_vars, input)
      attr(df, "psm_weights_col") <- src$weights_col
      df
    }) %>% bindEvent(input$run_analysis)

    # --- Multivariate Fit ---
    multi_fit <- reactive({
      req(cox_df(), input$multi_vars)
      df <- cox_df()
      wcol <- attr(df, "psm_weights_col")
      cols <- c("time", "event", input$multi_vars, if (!is.null(wcol)) c(wcol, "subclass"))
      df_sub <- df %>% select(all_of(cols)) %>% na.omit()
      form <- safe_formula("Surv(time, event)", input$multi_vars)
      tryCatch({
        if (!is.null(wcol)) coxph(form, data = df_sub, weights = df_sub[[wcol]], cluster = subclass, robust = TRUE)
        else coxph(form, data = df_sub)
      }, error = function(e) {
        showNotification(paste("Multivariate Cox failed:", e$message), type = "error")
        NULL
      })
    })

    uni_fits <- reactive({
      req(cox_df(), input$uni_vars)
      df <- cox_df()
      wcol <- attr(df, "psm_weights_col")
      fits <- list()
      for (v in input$uni_vars) {
        # local(): the fit re-reads df_sub through its formula environment, so
        # each variable needs its own or gtsummary sees the last loop's data.
        fits[[v]] <- local({
          cols <- c("time", "event", v, if (!is.null(wcol)) c(wcol, "subclass"))
          df_sub <- df %>% select(all_of(cols)) %>% na.omit()
          form <- safe_formula("Surv(time, event)", v)
          tryCatch({
            if (!is.null(wcol)) coxph(form, data = df_sub, weights = df_sub[[wcol]], cluster = subclass, robust = TRUE)
            else coxph(form, data = df_sub)
          }, error = function(e) NULL)
        })
      }
      fits
    })

    # --- Outputs ---
    output$uni_table <- render_gt({
      req(input$uni_vars, uni_fits())
      require_packages_ui(c("gtsummary", "broom.helpers"))
      fits <- uni_fits()
      valid <- names(fits)[!vapply(fits, is.null, logical(1))]
      validate(need(length(valid) > 0, "No univariate models could be fitted."))
      tryCatch({
        gtsummary::tbl_stack(
          lapply(fits[valid], function(f) gtsummary::tbl_regression(f, exponentiate = TRUE))
        ) %>% as_gt()
      }, error = function(e) {
        validate(need(FALSE, paste("Univariate table failed:", e$message)))
      })
    })

    output$multi_table <- render_gt({
      req(multi_fit())
      require_packages_ui(c("gtsummary", "broom.helpers"))
      tbl_regression(multi_fit(), exponentiate = TRUE) %>% as_gt()
    })

    concordance_df <- reactive({
      req(multi_fit())
      c_stat <- summary(multi_fit())$concordance
      data.frame(Metric = "Concordance", Value = round(unname(c_stat[1]), 3),
                 stringsAsFactors = FALSE)
    })

    output$concordance_table <- render_gt({
      req(concordance_df())
      concordance_df() %>% gt()
    })

    vif_df <- reactive({
      req(multi_fit(), input$show_vif)
      validate(need(length(input$multi_vars) >= 2, "Select at least 2 multivariate variables to compute VIF."))
      require_packages_ui("car")
      vif_res <- tryCatch(car::vif(multi_fit()), error = function(e) NULL)
      validate(need(!is.null(vif_res), "Could not compute VIF for this model."))
      if (is.matrix(vif_res)) {
        df <- as.data.frame(vif_res)
        df$Variable <- rownames(df)
        df$VIF <- (df$`GVIF^(1/(2*Df))`)^2
        res_df <- df %>% select(Variable, Df, GVIF, VIF)
      } else {
        res_df <- data.frame(Variable = names(vif_res), VIF = unname(vif_res),
                             stringsAsFactors = FALSE)
      }
      res_df %>%
        mutate(Interpretation = case_when(
          VIF < 2 ~ "No issue",
          VIF >= 2 & VIF <= 5 ~ "Mild correlation",
          VIF > 5 & VIF <= 10 ~ "Problematic",
          VIF > 10 ~ "Serious collinearity"
        ))
    })

    output$vif_table <- render_gt({
      req(vif_df())
      vif_df() %>%
        gt() %>%
        fmt_number(columns = any_of(c("GVIF", "VIF")), decimals = 2) %>%
        tab_header(title = "Variance Inflation Factor (VIF)")
    })

    # --- Univariate forest plots ---
    output$uni_forest_ui <- renderUI({
      req(input$show_uni_forest, uni_fits())
      fits <- uni_fits()
      valid <- names(fits)[!vapply(fits, is.null, logical(1))]
      validate(need(length(valid) > 0, "No univariate models could be fitted."))
      tagList(lapply(valid, function(v) {
        plotOutput(ns(paste0("uni_forest_", make.names(v))), height = "400px")
      }))
    })

    observe({
      req(input$show_uni_forest, uni_fits())
      fits <- uni_fits()
      for (v in names(fits)) {
        local({
          var_name <- v
          fit_obj <- fits[[var_name]]
          out_id <- paste0("uni_forest_", make.names(var_name))
          output[[out_id]] <- renderPlot({
            req(fit_obj)
            require_packages_ui(c("gtsummary", "broom.helpers", "patchwork"))
            custom_forest_plot(fit_obj, title_text = paste("Univariate:", var_name))
          })
        })
      }
    })

    # --- Forest ---
    output$multi_forest <- renderPlot({
      req(multi_fit())
      require_packages_ui("survminer")
      ggforest(multi_fit())
    })

    # --- Export Handlers ---
    output$dl_tbl_cox_uni <- downloadHandler(
      filename = function() "cox_univariate.csv",
      content = function(file) {
        req(cox_df(), input$uni_vars)
        df <- cox_df()
        wcol <- attr(df, "psm_weights_col")
        rows <- lapply(input$uni_vars, function(v) {
          cols <- c("time", "event", v, if (!is.null(wcol)) c(wcol, "subclass"))
          df_sub <- df %>% select(all_of(cols)) %>% na.omit()
          fit <- tryCatch({
            if (!is.null(wcol)) coxph(safe_formula("Surv(time, event)", v), data = df_sub, weights = df_sub[[wcol]], cluster = subclass, robust = TRUE)
            else coxph(safe_formula("Surv(time, event)", v), data = df_sub)
          }, error = function(e) NULL)
          if (is.null(fit)) return(NULL)
          broom::tidy(fit, exponentiate = TRUE) %>% mutate(variable = v)
        })
        rows <- Filter(Negate(is.null), rows)
        if (length(rows) > 0) write.csv(dplyr::bind_rows(rows), file, row.names = FALSE)
      }
    )

    output$dl_tbl_cox_multi <- downloadHandler(
      filename = function() "cox_multivariate.csv",
      content = function(file) {
        write.csv(as.data.frame(broom::tidy(multi_fit(), exponentiate = TRUE)), file)
      }
    )

    output$dl_tbl_concordance <- downloadHandler(
      filename = function() "cox_concordance.csv",
      content = function(file) {
        req(concordance_df())
        write.csv(concordance_df(), file, row.names = FALSE)
      }
    )

    output$dl_tbl_vif <- downloadHandler(
      filename = function() "cox_vif.csv",
      content = function(file) {
        req(vif_df())
        write.csv(vif_df(), file, row.names = FALSE)
      }
    )

    output$dl_plt_cox_forest <- downloadHandler(
      filename = function() "cox_forest_plot.png",
      content = function(file) {
        req(pkg_available("survminer"))
        p <- ggforest(multi_fit())
        ggsave(file, p, width = 10, height = 8)
      }
    )

    cox_manuscript_text <- reactive({
      req(cox_df())
      cox_batch_manuscript(
        uni_fits = if (length(input$uni_vars %||% character(0)) > 0) uni_fits() else NULL,
        uni_vars = input$uni_vars,
        multi_fit = if (length(input$multi_vars %||% character(0)) > 0) multi_fit() else NULL,
        show_concordance = isTRUE(input$show_concordance)
      )
    }) %>% bindEvent(input$run_analysis, ignoreNULL = FALSE)

    bind_manuscript_panel(output, "cox_main", cox_manuscript_text, "cox_regression_manuscript.txt")
  })
}
