# ============================================================================
# Module: Propensity Score Matching
# ============================================================================

psmUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "PSM Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("treatment_var_ui")),
        uiOutput(ns("treatment_event_ui")),
        hr(),
        uiOutput(ns("covariates_ui")),
        uiOutput(ns("ref_levels_ui")),
        hr(),
        h5("Matching Method"),
        selectInput(ns("match_method"), "Method:",
                    choices = c("Nearest Neighbor" = "nearest", "Optimal" = "optimal",
                                "Full" = "full", "Genetic" = "genetic")),
        selectInput(ns("distance_link"), "Propensity Model:",
                    choices = c("Logistic" = "Logit", "Probit" = "Probit")),
        numericInput(ns("ratio"), "Match Ratio (treated:control):", value = 1, min = 1, step = 1),
        numericInput(ns("caliper"), "Caliper (0 = none):", value = 0, min = 0, step = 0.01),
        hr(),
        h5("Optional Outcome Linkage"),
        tags$small(class = "text-muted", "Link a survival outcome to get a weighted KM curve and weighted Cox model on the matched cohort."),
        checkboxInput(ns("enable_outcome_linkage"), "Link a survival outcome", value = FALSE),
        conditionalPanel(
          condition = sprintf("input['%s']", ns("enable_outcome_linkage")),
          survivalVarsUI(ns)
        ),
        analysis_controls(ns)
      ),
      column(9,
        box(
          title = "Sample Size Flow", status = "info", width = 12,
          uiOutput(ns("flow_box"))
        ),
        box(
          title = "Covariate Balance", status = "primary", width = 12,
          table_controls(ns, "psm_balance"),
          div(id = ns("cont_psm_balance"),
            withSpinner(gt_output(ns("balance_table")), type = 6, color = "#7c3aed")
          ),
          hr(),
          plot_controls(ns, "psm_love", "Love Plot"),
          withSpinner(plotOutput(ns("love_plot"), height = "450px"), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Propensity Score Overlap", status = "info", width = 12,
          plot_controls(ns, "psm_overlap", "Overlap Plot"),
          withSpinner(plotOutput(ns("overlap_plot"), height = "400px"), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Table 1 — Before Matching", status = "warning", width = 6,
          table_controls(ns, "psm_table1_before"),
          div(id = ns("cont_psm_table1_before"),
            withSpinner(gt_output(ns("table1_before")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Table 1 — After Matching", status = "success", width = 6,
          table_controls(ns, "psm_table1_after"),
          div(id = ns("cont_psm_table1_after"),
            withSpinner(gt_output(ns("table1_after")), type = 6, color = "#7c3aed")
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s']", ns("enable_outcome_linkage")),
          box(
            title = "Weighted Kaplan-Meier (Matched Cohort)", status = "success", width = 12,
            plot_controls(ns, "psm_km", "Weighted KM Plot"),
            withSpinner(plotOutput(ns("weighted_km_plot"), height = "450px"), type = 6, color = "#7c3aed")
          ),
          box(
            title = "Weighted Cox Model (Matched Cohort)", status = "success", width = 12,
            table_controls(ns, "psm_cox"),
            div(id = ns("cont_psm_cox"),
              withSpinner(gt_output(ns("weighted_cox_table")), type = 6, color = "#7c3aed")
            )
          )
        ),
        box(
          title = "Manuscript Results", status = "success", width = 12,
          manuscript_panel(ns, "psm_main", "Results text for your manuscript")
        )
      )
    )
  )
}

psmServer <- function(id, dataset, psm_store, current_theme, request_packages = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    psm_run_trigger <- reactiveVal(0L)

    observeEvent(input$run_analysis, {
      method <- input$match_method %||% "nearest"
      method_pkgs <- psm_method_packages(method)
      needed <- unique(c(tab_packages("tab_psm"), method_pkgs))
      label <- if (length(method_pkgs) > 0L) {
        paste0("Propensity Score Matching (", method, " method)")
      } else {
        "Propensity Score Matching"
      }

      if (!is.null(request_packages)) {
        request_packages(
          pkgs = needed,
          label = label,
          on_ready = function() {
            psm_run_trigger(psm_run_trigger() + 1L)
          }
        )
      } else {
        psm_run_trigger(psm_run_trigger() + 1L)
      }
    })

    output$treatment_var_ui <- renderUI({
      req(dataset())
      selectInput(ns("treatment_var"), "Treatment/Exposure Variable:", choices = get_factor_cols(dataset()))
    })
    output$treatment_event_ui <- renderUI({
      req(dataset(), input$treatment_var)
      vals <- unique(na.omit(dataset()[[input$treatment_var]]))
      selectInput(ns("treatment_event"), "Treated Group Value:", choices = vals)
    })
    output$covariates_ui <- renderUI({
      req(dataset())
      selectizeInput(ns("covariates"), "Covariates to Balance On:", choices = names(dataset()), multiple = TRUE)
    })
    output$ref_levels_ui <- renderUI({
      req(dataset(), input$covariates)
      df <- as.data.frame(dataset())
      if (length(input$covariates) == 0) return(NULL)
      ui_list <- list()
      for (var in input$covariates) {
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
    register_survival_vars(input, output, session, dataset)

    psm_prep <- reactive({
      req(dataset(), input$treatment_var, input$treatment_event, input$covariates)
      df <- as.data.frame(dataset())
      df$.psm_treat <- ifelse(df[[input$treatment_var]] == input$treatment_event, 1, 0)
      df <- apply_releveling(df, input$covariates, input)

      # Carry the linked outcome columns through matching so the matched
      # cohort can also feed the weighted KM/Cox step below — only when the
      # user has explicitly opted in, since the survival pickers otherwise
      # default to the dataset's first two columns.
      outcome_cols <- character(0)
      if (isTRUE(input$enable_outcome_linkage) &&
          nzchar(input$time_var %||% "") && nzchar(input$event_var %||% "")) {
        outcome_cols <- c(input$time_var, input$event_var)
      }
      cols <- unique(c(".psm_treat", input$covariates, outcome_cols))
      df_sub <- df %>% select(all_of(cols)) %>% na.omit()
      validate(need(nrow(df_sub) > 10, "Not enough complete cases to match."))
      validate(need(length(unique(df_sub$.psm_treat)) == 2, "Treatment variable must have both a treated and a control group present."))
      form <- safe_formula(".psm_treat", input$covariates)
      list(df_sub = df_sub, form = form, method = input$match_method %||% "nearest")
    }) %>% bindEvent(psm_run_trigger(), ignoreInit = TRUE)

    match_obj <- reactive({
      req(psm_prep())
      p <- psm_prep()
      require_packages_ui(c("MatchIt", psm_method_packages(p$method)))
      args <- list(
        formula = p$form, data = p$df_sub, method = p$method,
        distance = "glm", link = tolower(input$distance_link), ratio = input$ratio
      )
      if (!is.null(input$caliper) && input$caliper > 0) args$caliper <- input$caliper
      tryCatch(
        do.call(MatchIt::matchit, args),
        error = function(e) {
          showNotification(paste("Matching failed:", e$message), type = "error")
          NULL
        }
      )
    })

    matched_data <- reactive({
      req(match_obj())
      MatchIt::match.data(match_obj())
    })

    bal_tab <- reactive({
      req(match_obj())
      require_packages_ui("cobalt")
      tryCatch(cobalt::bal.tab(match_obj(), un = TRUE, binary = "std"), error = function(e) NULL)
    })

    match_summary <- reactive({
      req(match_obj(), psm_prep())
      p <- psm_prep()
      md <- matched_data()
      list(
        n_treated_before = sum(p$df_sub$.psm_treat == 1),
        n_control_before = sum(p$df_sub$.psm_treat == 0),
        n_treated_after = sum(md$.psm_treat == 1),
        n_control_after = sum(md$.psm_treat == 0)
      )
    })

    # Write matched cohort back to the shared psm_store for other modules
    observe({
      req(match_obj(), matched_data())
      psm_store$matched_data <- matched_data()
      psm_store$weights_col <- "weights"
      psm_store$treatment_var <- ".psm_treat"
      psm_store$ready <- TRUE
    })

    output$flow_box <- renderUI({
      req(match_summary())
      ms <- match_summary()
      interpretation_box(
        paste0(
          "Before matching: ", ms$n_treated_before, " treated, ", ms$n_control_before, " control. ",
          "After matching: ", ms$n_treated_after, " treated, ", ms$n_control_after, " control."
        ),
        type = "info"
      )
    })

    output$balance_table <- render_gt({
      req(bal_tab())
      bt <- bal_tab()$Balance
      bt$Variable <- rownames(bt)
      bt <- bt %>% select(Variable, dplyr::everything())
      rownames(bt) <- NULL
      bt %>% gt() %>% tab_header(title = "Covariate Balance (Standardized Mean Differences)")
    })

    love_plot_obj <- reactive({
      req(match_obj())
      require_packages_ui("cobalt")
      tryCatch(
        cobalt::love.plot(match_obj(), stat = "mean.diffs", abs = TRUE, binary = "std",
                          thresholds = c(m = 0.1), colors = c("#ef4444", "#7c3aed")),
        error = function(e) NULL
      )
    })

    output$love_plot <- renderPlot({
      req(love_plot_obj())
      love_plot_obj()
    })

    overlap_plot_obj <- reactive({
      req(match_obj(), psm_prep())
      df <- data.frame(distance = match_obj()$distance, treat = factor(psm_prep()$df_sub$.psm_treat, labels = c("Control", "Treated")))
      ggplot(df, aes(x = distance, fill = treat)) +
        geom_density(alpha = 0.5) +
        scale_fill_manual(values = c("Control" = "#3b82f6", "Treated" = "#7c3aed"), name = NULL) +
        labs(x = "Propensity Score", y = "Density", title = "Propensity Score Overlap (Pre-Match)") +
        theme_celestial(current_theme())
    })

    output$overlap_plot <- renderPlot({
      req(overlap_plot_obj())
      overlap_plot_obj()
    })

    table1_before_tbl <- reactive({
      req(psm_prep(), input$covariates)
      require_packages_ui("gtsummary")
      df <- psm_prep()$df_sub %>% select(.psm_treat, all_of(input$covariates))
      tryCatch(
        gtsummary::tbl_summary(df, by = .psm_treat) %>% gtsummary::add_p(),
        error = function(e) NULL
      )
    })

    table1_after_tbl <- reactive({
      req(matched_data(), input$covariates)
      require_packages_ui("gtsummary")
      df <- matched_data() %>% select(.psm_treat, all_of(input$covariates))
      tryCatch(
        gtsummary::tbl_summary(df, by = .psm_treat) %>% gtsummary::add_p(),
        error = function(e) NULL
      )
    })

    output$table1_before <- render_gt({
      validate(need(!is.null(table1_before_tbl()), "Table 1 could not be built for these covariates."))
      table1_before_tbl() %>% gtsummary::as_gt()
    })

    output$table1_after <- render_gt({
      validate(need(!is.null(table1_after_tbl()), "Table 1 could not be built for these covariates."))
      table1_after_tbl() %>% gtsummary::as_gt()
    })

    # --- Optional weighted outcome analysis on the matched cohort ---
    weighted_data <- reactive({
      req(isTRUE(input$enable_outcome_linkage), matched_data(), input$time_var, input$event_var, input$event_target)
      df <- matched_data()
      df$time <- as.numeric(df[[input$time_var]])
      df$event <- ifelse(df[[input$event_var]] == input$event_target, 1, 0)
      df[complete.cases(df[, c("time", "event", "weights")]), ]
    })

    weighted_km_fit <- reactive({
      req(weighted_data())
      survfit(Surv(time, event) ~ .psm_treat, data = weighted_data(), weights = weighted_data()$weights)
    })

    weighted_cox_fit <- reactive({
      req(weighted_data())
      tryCatch(
        coxph(Surv(time, event) ~ .psm_treat, data = weighted_data(), weights = weighted_data()$weights, cluster = subclass, robust = TRUE),
        error = function(e) {
          showNotification(paste("Weighted Cox model failed:", e$message), type = "error")
          NULL
        }
      )
    })

    # survival::survdiff() (and therefore survminer's pval = TRUE) has no
    # weights argument, so an on-plot log-rank p-value for a weighted KM fit
    # would silently be the *unweighted* test. Derive the p-value from the
    # already-weighted Cox model instead (robust Wald test on the treatment
    # term) and label it accordingly.
    weighted_km_pval_label <- reactive({
      fit <- tryCatch(weighted_cox_fit(), error = function(e) NULL)
      if (is.null(fit)) return(NULL)
      s <- tryCatch(summary(fit), error = function(e) NULL)
      if (is.null(s) || is.null(s$coefficients) || nrow(s$coefficients) == 0) return(NULL)
      p <- s$coefficients[1, ncol(s$coefficients)]
      if (is.na(p)) return(NULL)
      paste0("Weighted Cox p = ", format_pval(p))
    })

    output$weighted_km_plot <- renderPlot({
      req(weighted_km_fit(), weighted_data())
      require_packages_ui("survminer")
      pval_label <- weighted_km_pval_label()
      p <- ggsurvplot(weighted_km_fit(), data = weighted_data(), pval = pval_label %||% FALSE,
                       palette = onco_palette, ggtheme = theme_celestial(current_theme()),
                       title = "Weighted Kaplan-Meier (Matched Cohort)")
      print(p)
    })

    output$weighted_cox_table <- render_gt({
      req(weighted_cox_fit())
      require_packages_ui(c("gtsummary", "broom.helpers"))
      tbl_regression(weighted_cox_fit(), exponentiate = TRUE) %>% bold_p() %>% as_gt()
    })

    output$dl_tbl_psm_balance <- downloadHandler(
      filename = function() "psm_balance.csv",
      content = function(file) {
        req(bal_tab())
        bt <- bal_tab()$Balance
        bt$Variable <- rownames(bt)
        write.csv(bt, file, row.names = FALSE)
      }
    )
    output$dl_plt_psm_love <- downloadHandler(
      filename = function() "psm_love_plot.png",
      content = function(file) { req(love_plot_obj()); ggsave(file, love_plot_obj(), width = 9, height = 6) }
    )
    output$dl_plt_psm_overlap <- downloadHandler(
      filename = function() "psm_overlap.png",
      content = function(file) { req(overlap_plot_obj()); ggsave(file, overlap_plot_obj(), width = 8, height = 6) }
    )
    output$dl_tbl_psm_table1_before <- downloadHandler(
      filename = function() "psm_table1_before.csv",
      content = function(file) {
        req(table1_before_tbl())
        write.csv(gtsummary::as_tibble(table1_before_tbl()), file, row.names = FALSE)
      }
    )
    output$dl_tbl_psm_table1_after <- downloadHandler(
      filename = function() "psm_table1_after.csv",
      content = function(file) {
        req(table1_after_tbl())
        write.csv(gtsummary::as_tibble(table1_after_tbl()), file, row.names = FALSE)
      }
    )
    output$dl_plt_psm_km <- downloadHandler(
      filename = function() "psm_weighted_km.png",
      content = function(file) {
        req(weighted_km_fit(), weighted_data(), pkg_available("survminer"))
        pval_label <- weighted_km_pval_label()
        p <- ggsurvplot(weighted_km_fit(), data = weighted_data(), pval = pval_label %||% FALSE,
                         palette = onco_palette, ggtheme = theme_celestial(current_theme()))
        png(file, width = 1000, height = 700, res = 130)
        print(p)
        dev.off()
      }
    )
    output$dl_tbl_psm_cox <- downloadHandler(
      filename = function() "psm_weighted_cox.csv",
      content = function(file) {
        req(weighted_cox_fit())
        write.csv(broom::tidy(weighted_cox_fit(), exponentiate = TRUE, conf.int = TRUE), file, row.names = FALSE)
      }
    )

    psm_manuscript_text <- reactive({
      req(match_obj(), match_summary())
      bt <- bal_tab()
      psm_manuscript(
        match_summary = match_summary(),
        bal_before = if (!is.null(bt)) bt$Balance$Diff.Un else NULL,
        bal_after = if (!is.null(bt)) bt$Balance$Diff.Adj else NULL,
        method = psm_prep()$method,
        ratio = input$ratio,
        treatment_var = input$treatment_var,
        covariates = input$covariates,
        outcome_fit = if (isTRUE(input$enable_outcome_linkage)) weighted_cox_fit() else NULL,
        outcome_label = input$time_var
      )
    }) %>% bindEvent(psm_run_trigger(), ignoreInit = TRUE)

    bind_manuscript_panel(output, "psm_main", psm_manuscript_text, "psm_manuscript.txt")
  })
}
