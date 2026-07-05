# ============================================================================
# Module: Compare Means (T-tests, ANOVA, Non-parametric)
# ============================================================================

compareMeansUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Compare Means Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("dep_var_ui")),
        uiOutput(ns("group_var_ui")),
        hr(),
        h5("Test Options"),
        selectInput(ns("test_type"), "Test Type:",
                    choices = c("Auto-Detect (Recommended)" = "auto",
                                "Independent t-test" = "t_ind",
                                "Welch's t-test" = "t_welch",
                                "Paired t-test" = "t_paired",
                                "Mann-Whitney U" = "mann_whitney",
                                "Wilcoxon signed-rank" = "wilcoxon",
                                "One-way ANOVA" = "anova",
                                "Welch's ANOVA" = "welch_anova",
                                "Kruskal-Wallis" = "kruskal")),
        checkboxInput(ns("show_posthoc"), "Show Post-hoc Tests", FALSE),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_posthoc")),
          selectInput(ns("posthoc_method"), "Post-hoc Method:",
                      choices = c("Tukey HSD" = "tukey",
                                  "Bonferroni" = "bonferroni",
                                  "Dunn's Test" = "dunn"))
        ),
        hr(),
        checkboxInput(ns("show_violin"), "Show Violin Plot", FALSE),
        checkboxInput(ns("show_effect"), "Show Effect Size", TRUE),
        hr(),
        downloadButton(ns("download_results"), "Download Results", class = "btn-info btn-sm")
      ),
      column(9,
        box(
          title = "Test Recommendation", status = "info", width = 12,
          uiOutput(ns("recommendation_box"))
        ),
        box(
          title = "Group Summary", status = "primary", width = 12,
          withSpinner(gt_output(ns("group_summary")), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Test Results", status = "success", width = 12,
          withSpinner(gt_output(ns("test_results")), type = 6, color = "#7c3aed"),
          uiOutput(ns("test_interpretation")),
          conditionalPanel(
            condition = sprintf("input['%s'] == true", ns("show_effect")),
            gt_output(ns("effect_size_table"))
          )
        ),
        box(
          title = "Visualization", width = 12,
          plotOutput(ns("comparison_plot"), height = "400px")
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_posthoc")),
          box(
            title = "Post-hoc Comparisons", status = "warning", width = 12,
            withSpinner(gt_output(ns("posthoc_table")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Assumption Checks", status = "info", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          gt_output(ns("assumption_table")),
          uiOutput(ns("assumption_interpretation"))
        )
      )
    )
  )
}

compareMeansServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$dep_var_ui <- renderUI({
      req(dataset())
      num_cols <- get_numeric_cols(dataset())
      selectInput(ns("dep_var"), "Dependent Variable (Numeric):", choices = num_cols)
    })

    output$group_var_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("group_var"), "Grouping Variable:", choices = fac_cols)
    })

    # Prepared data
    analysis_data <- reactive({
      req(dataset(), input$dep_var, input$group_var)
      df <- dataset()
      data.frame(
        value = as.numeric(df[[input$dep_var]]),
        group = as.factor(df[[input$group_var]]),
        stringsAsFactors = FALSE
      ) %>% na.omit()
    })

    n_groups <- reactive({
      req(analysis_data())
      length(unique(analysis_data()$group))
    })

    # Assumption checks
    assumptions <- reactive({
      req(analysis_data())
      ad <- analysis_data()
      groups <- split(ad$value, ad$group)
      groups <- groups[sapply(groups, length) >= 3]

      # Normality per group
      normality <- sapply(groups, function(x) {
        if (length(x) > 5000) return(NA)
        shapiro.test(x)$p.value
      })
      all_normal <- all(na.omit(normality) >= 0.05)

      # Levene's test
      levene_p <- NA
      if (length(groups) >= 2) {
        tryCatch({
          lt <- car::leveneTest(value ~ group, data = ad)
          levene_p <- lt$`Pr(>F)`[1]
        }, error = function(e) NULL)
      }
      equal_var <- !is.na(levene_p) && levene_p >= 0.05

      list(
        normality = normality,
        all_normal = all_normal,
        levene_p = levene_p,
        equal_var = equal_var
      )
    })

    # Test recommendation
    output$recommendation_box <- renderUI({
      req(analysis_data(), assumptions())
      a <- assumptions()
      ng <- n_groups()
      test_name <- suggest_test(ng, a$all_normal, is_paired = FALSE, is_equal_var = a$equal_var)

      tagList(
        tags$div(
          style = "background: linear-gradient(135deg, #7c3aed, #5b21b6); color:white; padding:14px; border-radius:8px;",
          tags$h5(icon("lightbulb"), " Recommended Test", style = "margin-top:0; color:white;"),
          tags$p(style = "font-size:16px; font-weight:bold; margin:5px 0; color:white;", test_name),
          tags$small(style = "color:#ddd6fe;",
            paste0("Based on: ", ng, " groups, ",
                   if (a$all_normal) "normal" else "non-normal",
                   " distribution, ",
                   if (a$equal_var) "equal" else "unequal",
                   " variances"))
        )
      )
    })

    # Group summary table
    output$group_summary <- render_gt({
      req(analysis_data())
      ad <- analysis_data()
      ad %>%
        group_by(group) %>%
        summarise(
          N = n(),
          Mean = round(mean(value), 2),
          SD = round(sd(value), 2),
          Median = round(median(value), 2),
          IQR = round(IQR(value), 2),
          Min = round(min(value), 2),
          Max = round(max(value), 2),
          .groups = "drop"
        ) %>%
        gt() %>%
        tab_header(title = paste("Summary:", input$dep_var, "by", input$group_var)) %>%
        cols_label(group = input$group_var) %>%
        tab_options(table.width = pct(100))
    })

    # Main test
    output$test_results <- render_gt({
      req(analysis_data())
      ad <- analysis_data()
      ng <- n_groups()
      a <- assumptions()

      test_type <- input$test_type
      if (test_type == "auto") {
        test_type <- if (ng == 2) {
          if (a$all_normal) { if (a$equal_var) "t_ind" else "t_welch" }
          else "mann_whitney"
        } else {
          if (a$all_normal) { if (a$equal_var) "anova" else "welch_anova" }
          else "kruskal"
        }
      }

      result <- tryCatch({
        switch(test_type,
          "t_ind" = {
            t <- t.test(value ~ group, data = ad, var.equal = TRUE)
            data.frame(Test = "Independent t-test", Statistic = round(t$statistic, 3),
                       df = round(t$parameter, 1), p_value = t$p.value)
          },
          "t_welch" = {
            t <- t.test(value ~ group, data = ad, var.equal = FALSE)
            data.frame(Test = "Welch's t-test", Statistic = round(t$statistic, 3),
                       df = round(t$parameter, 1), p_value = t$p.value)
          },
          "t_paired" = {
            groups <- split(ad$value, ad$group)
            if (length(groups) != 2 || length(groups[[1]]) != length(groups[[2]])) {
              data.frame(Test = "Error", Statistic = NA, df = NA,
                         p_value = NA, Note = "Paired test requires exactly 2 equal-sized groups")
            } else {
              t <- t.test(groups[[1]], groups[[2]], paired = TRUE)
              data.frame(Test = "Paired t-test", Statistic = round(t$statistic, 3),
                         df = round(t$parameter, 1), p_value = t$p.value)
            }
          },
          "mann_whitney" = {
            w <- wilcox.test(value ~ group, data = ad)
            data.frame(Test = "Mann-Whitney U", Statistic = round(w$statistic, 1),
                       df = NA, p_value = w$p.value)
          },
          "wilcoxon" = {
            groups <- split(ad$value, ad$group)
            w <- wilcox.test(groups[[1]], groups[[2]], paired = TRUE)
            data.frame(Test = "Wilcoxon Signed-Rank", Statistic = round(w$statistic, 1),
                       df = NA, p_value = w$p.value)
          },
          "anova" = {
            fit <- aov(value ~ group, data = ad)
            s <- summary(fit)[[1]]
            data.frame(Test = "One-way ANOVA", Statistic = round(s$`F value`[1], 3),
                       df = paste0(s$Df[1], ", ", s$Df[2]), p_value = s$`Pr(>F)`[1])
          },
          "welch_anova" = {
            w <- oneway.test(value ~ group, data = ad, var.equal = FALSE)
            data.frame(Test = "Welch's ANOVA", Statistic = round(w$statistic, 3),
                       df = paste0(round(w$parameter[1]), ", ", round(w$parameter[2], 1)),
                       p_value = w$p.value)
          },
          "kruskal" = {
            k <- kruskal.test(value ~ group, data = ad)
            data.frame(Test = "Kruskal-Wallis", Statistic = round(k$statistic, 3),
                       df = k$parameter, p_value = k$p.value)
          }
        )
      }, error = function(e) {
        data.frame(Test = "Error", Statistic = NA, df = NA, p_value = NA,
                   Note = e$message)
      })

      result %>%
        gt() %>%
        tab_header(title = "Test Results") %>%
        fmt(columns = "p_value", fns = function(x) format_pval(x)) %>%
        cols_label(p_value = "p-value") %>%
        tab_options(table.width = pct(80))
    })

    # Test interpretation
    output$test_interpretation <- renderUI({
      req(analysis_data())
      ad <- analysis_data()
      ng <- n_groups()
      a <- assumptions()

      test_type <- input$test_type
      if (test_type == "auto") {
        test_type <- if (ng == 2) {
          if (a$all_normal) { if (a$equal_var) "t_ind" else "t_welch" }
          else "mann_whitney"
        } else {
          if (a$all_normal) "anova" else "kruskal"
        }
      }

      p <- tryCatch({
        switch(test_type,
          "t_ind" =, "t_welch" = t.test(value ~ group, data = ad)$p.value,
          "mann_whitney" = wilcox.test(value ~ group, data = ad)$p.value,
          "anova" = summary(aov(value ~ group, data = ad))[[1]]$`Pr(>F)`[1],
          "kruskal" = kruskal.test(value ~ group, data = ad)$p.value,
          NA
        )
      }, error = function(e) NA)

      if (is.na(p)) return(NULL)

      if (p < 0.05) {
        interpretation_box(
          paste0("There is a statistically significant difference in '", input$dep_var,
                 "' across groups of '", input$group_var, "' (p = ", format_pval(p),
                 "). ", if (ng > 2) "Post-hoc tests can identify which groups differ." else ""),
          type = "success"
        )
      } else {
        interpretation_box(
          paste0("No statistically significant difference in '", input$dep_var,
                 "' across groups of '", input$group_var, "' (p = ", format_pval(p), ")."),
          type = "info"
        )
      }
    })

    # Effect size
    output$effect_size_table <- render_gt({
      req(analysis_data())
      ad <- analysis_data()
      ng <- n_groups()

      tryCatch({
        if (ng == 2) {
          if (pkg_available("effectsize")) {
            d <- effectsize::cohens_d(value ~ group, data = ad)
            data.frame(
              Measure = "Cohen's d",
              Value = round(d$Cohens_d, 3),
              CI_Lower = round(d$CI_low, 3),
              CI_Upper = round(d$CI_high, 3),
              Interpretation = effectsize::interpret_d(abs(d$Cohens_d))
            ) %>% gt() %>%
              tab_header(title = "Effect Size") %>%
              tab_options(table.width = pct(70))
          }
        } else {
          if (pkg_available("effectsize")) {
            fit <- aov(value ~ group, data = ad)
            eta <- effectsize::eta_squared(fit)
            data.frame(
              Measure = "Eta-squared (\u03B7\u00B2)",
              Value = round(eta$Eta2, 3),
              CI_Lower = round(eta$CI_low, 3),
              CI_Upper = round(eta$CI_high, 3),
              Interpretation = effectsize::interpret_eta_squared(eta$Eta2)
            ) %>% gt() %>%
              tab_header(title = "Effect Size") %>%
              tab_options(table.width = pct(70))
          }
        }
      }, error = function(e) {
        data.frame(Note = paste("Effect size calculation error:", e$message)) %>% gt()
      })
    })

    # Comparison plot
    output$comparison_plot <- renderPlot({
      req(analysis_data())
      ad <- analysis_data()

      if (isTRUE(input$show_violin)) {
        ggplot(ad, aes(x = group, y = value, fill = group)) +
          geom_violin(alpha = 0.6, trim = FALSE) +
          geom_boxplot(width = 0.15, alpha = 0.8) +
          scale_fill_manual(values = onco_palette) +
          labs(title = paste(input$dep_var, "by", input$group_var),
               x = input$group_var, y = input$dep_var) +
          theme_oncodash() + theme(legend.position = "none")
      } else {
        ggplot(ad, aes(x = group, y = value, fill = group)) +
          geom_boxplot(alpha = 0.75, outlier.color = "#ef4444", outlier.shape = 1) +
          geom_jitter(width = 0.15, alpha = 0.3, size = 1.5) +
          scale_fill_manual(values = onco_palette) +
          labs(title = paste(input$dep_var, "by", input$group_var),
               x = input$group_var, y = input$dep_var) +
          theme_oncodash() + theme(legend.position = "none")
      }
    })

    # Post-hoc tests
    output$posthoc_table <- render_gt({
      req(analysis_data(), n_groups() >= 3, input$show_posthoc)
      ad <- analysis_data()

      tryCatch({
        result <- switch(input$posthoc_method,
          "tukey" = {
            fit <- aov(value ~ group, data = ad)
            tk <- TukeyHSD(fit)$group
            data.frame(
              Comparison = rownames(tk),
              Difference = round(tk[, "diff"], 3),
              Lower_CI = round(tk[, "lwr"], 3),
              Upper_CI = round(tk[, "upr"], 3),
              p_adjusted = tk[, "p adj"]
            )
          },
          "bonferroni" = {
            pw <- pairwise.t.test(ad$value, ad$group, p.adjust.method = "bonferroni")
            p_mat <- pw$p.value
            comparisons <- which(!is.na(p_mat), arr.ind = TRUE)
            data.frame(
              Comparison = paste(rownames(p_mat)[comparisons[, 1]],
                                 "vs",
                                 colnames(p_mat)[comparisons[, 2]]),
              p_adjusted = p_mat[comparisons]
            )
          },
          "dunn" = {
            if (pkg_available("rstatix")) {
              dt <- rstatix::dunn_test(value ~ group, data = ad)
              data.frame(
                Comparison = paste(dt$group1, "vs", dt$group2),
                Statistic = round(dt$statistic, 3),
                p_adjusted = dt$p.adj,
                Significance = dt$p.adj.signif
              )
            } else {
              data.frame(Note = "rstatix package required for Dunn's test")
            }
          }
        )

        result %>%
          gt() %>%
          tab_header(title = "Post-hoc Pairwise Comparisons") %>%
          fmt(columns = any_of("p_adjusted"), fns = function(x) format_pval(x)) %>%
          tab_options(table.width = pct(90))
      }, error = function(e) {
        data.frame(Error = e$message) %>% gt()
      })
    })

    # Assumption checks table
    output$assumption_table <- render_gt({
      req(assumptions())
      a <- assumptions()

      norm_df <- data.frame(
        Group = names(a$normality),
        Shapiro_p = sapply(a$normality, function(x) if (is.na(x)) "N/A" else format_pval(x)),
        Normal = sapply(a$normality, function(x) if (is.na(x)) "N/A" else if (x >= 0.05) "Yes" else "No"),
        stringsAsFactors = FALSE
      )

      levene_df <- data.frame(
        Test = "Levene's Test",
        p_value = if (is.na(a$levene_p)) "N/A" else format_pval(a$levene_p),
        Result = if (is.na(a$levene_p)) "N/A" else if (a$levene_p >= 0.05) "Equal variances" else "Unequal variances",
        stringsAsFactors = FALSE
      )

      tagList(
        norm_df %>% gt() %>% tab_header(title = "Normality (Shapiro-Wilk per group)"),
        levene_df %>% gt() %>% tab_header(title = "Homogeneity of Variances")
      )
    })

    output$assumption_interpretation <- renderUI({
      req(assumptions())
      a <- assumptions()
      msgs <- list()
      if (!a$all_normal) {
        msgs[[1]] <- interpretation_box(
          "At least one group violates normality. Non-parametric tests are recommended.",
          type = "warning"
        )
      }
      if (!is.na(a$levene_p) && a$levene_p < 0.05) {
        msgs[[2]] <- interpretation_box(
          paste0("Variances are significantly unequal (Levene's p = ", format_pval(a$levene_p),
                 "). Use Welch's correction."),
          type = "warning"
        )
      }
      if (length(msgs) > 0) tagList(msgs)
    })

    output$download_results <- downloadHandler(
      filename = function() "compare_means_results.csv",
      content = function(file) {
        ad <- analysis_data()
        summary_df <- ad %>% group_by(group) %>%
          summarise(N = n(), Mean = mean(value), SD = sd(value), Median = median(value), .groups = "drop")
        write.csv(summary_df, file, row.names = FALSE)
      }
    )
  })
}
