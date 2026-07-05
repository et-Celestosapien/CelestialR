# ============================================================================
# Module: Restricted Mean Survival Time (RMST)
# ============================================================================

rmstUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "RMST Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("time_var_ui")),
        uiOutput(ns("event_var_ui")),
        uiOutput(ns("event_target_ui")),
        hr(),
        uiOutput(ns("group_var_ui")),
        numericInput(ns("tau"), "\u03C4 (Restriction Time, months):",
                     value = 60, min = 1, step = 1),
        helpText("RMST is the area under the KM curve up to \u03C4."),
        hr(),
        tags$div(
          style = "background-color: #f0fdf4; padding:10px; border-radius:6px; border-left:3px solid #10b981;",
          tags$b("Advantage:"), " RMST does NOT require the proportional hazards assumption. ",
          "Use when PH is violated."
        ),
        hr(),
        downloadButton(ns("download_results"), "Download Results", class = "btn-info btn-sm")
      ),
      column(9,
        box(
          title = "RMST Results", status = "primary", width = 12,
          withSpinner(gt_output(ns("rmst_table")), type = 6, color = "#7c3aed"),
          uiOutput(ns("rmst_interpretation"))
        ),
        box(
          title = "RMST Comparison", status = "success", width = 12,
          withSpinner(gt_output(ns("rmst_comparison")), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Visualization", status = "info", width = 12,
          withSpinner(plotOutput(ns("rmst_plot"), height = "450px"), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Interpretation Guide", status = "info", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          tags$div(style = "padding:10px;",
            tags$h5("What is RMST?"),
            tags$ul(
              tags$li("RMST = the average time patients survive (event-free) up to restriction time \u03C4."),
              tags$li("Expressed in the same unit as the time variable (months)."),
              tags$li(tags$b("RMST Difference:"), " Direct difference in mean survival between groups."),
              tags$li(tags$b("RMST Ratio:"), " Ratio of mean survival between groups."),
              tags$li(tags$b("RMTL:"), " Restricted Mean Time Lost = \u03C4 - RMST (time lost due to events)."),
              tags$li("Unlike hazard ratios, RMST has a direct clinical interpretation.")
            )
          )
        )
      )
    )
  )
}

rmstServer <- function(id, dataset, current_theme) {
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
    output$group_var_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("group_var"), "Grouping Variable (2 groups):", choices = fac_cols)
    })

    # Prepared data
    rmst_data <- reactive({
      req(dataset(), input$time_var, input$event_var, input$event_target, input$group_var)
      df <- as.data.frame(dataset())
      df$time <- as.numeric(df[[input$time_var]])
      df$event <- ifelse(df[[input$event_var]] == input$event_target, 1, 0)
      df$group <- as.factor(df[[input$group_var]])
      df <- df[complete.cases(df[, c("time", "event", "group")]), ]
      df
    })

    # RMST table
    output$rmst_table <- render_gt({
      req(rmst_data(), pkg_available("survRM2"), input$tau)
      df <- rmst_data()

      tryCatch({
        # Ensure binary group
        grp_levels <- levels(df$group)
        validate(need(length(grp_levels) == 2, "RMST comparison requires exactly 2 groups."))

        arm <- ifelse(df$group == grp_levels[2], 1, 0)
        result <- survRM2::rmst2(df$time, df$event, arm, tau = input$tau)

        # Extract RMST per group
        rmst1 <- result$RMST.arm0
        rmst2 <- result$RMST.arm1

        data.frame(
          Group = c(grp_levels[1], grp_levels[2]),
          RMST = round(c(rmst1$rmst["Est."], rmst2$rmst["Est."]), 2),
          SE = round(c(rmst1$rmst["se"], rmst2$rmst["se"]), 3),
          Lower_CI = round(c(rmst1$rmst["lower .95"], rmst2$rmst["lower .95"]), 2),
          Upper_CI = round(c(rmst1$rmst["upper .95"], rmst2$rmst["upper .95"]), 2),
          stringsAsFactors = FALSE
        ) %>%
          gt() %>%
          tab_header(title = paste0("RMST up to \u03C4 = ", input$tau, " months")) %>%
          cols_label(Lower_CI = "Lower 95% CI", Upper_CI = "Upper 95% CI") %>%
          tab_options(table.width = pct(80))
      }, error = function(e) data.frame(Error = e$message) %>% gt())
    })

    # RMST comparison
    output$rmst_comparison <- render_gt({
      req(rmst_data(), pkg_available("survRM2"), input$tau)
      df <- rmst_data()

      tryCatch({
        grp_levels <- levels(df$group)
        validate(need(length(grp_levels) == 2, "Need exactly 2 groups."))

        arm <- ifelse(df$group == grp_levels[2], 1, 0)
        result <- survRM2::rmst2(df$time, df$event, arm, tau = input$tau)

        diff_est <- result$unadjusted.result[1, ]
        ratio_est <- result$unadjusted.result[2, ]
        rmtl_est <- result$unadjusted.result[3, ]

        data.frame(
          Measure = c(
            paste0("RMST Difference (", grp_levels[2], " - ", grp_levels[1], ")"),
            paste0("RMST Ratio (", grp_levels[2], " / ", grp_levels[1], ")"),
            paste0("RMTL Ratio (", grp_levels[2], " / ", grp_levels[1], ")")
          ),
          Estimate = round(c(diff_est[1], ratio_est[1], rmtl_est[1]), 3),
          Lower_CI = round(c(diff_est[2], ratio_est[2], rmtl_est[2]), 3),
          Upper_CI = round(c(diff_est[3], ratio_est[3], rmtl_est[3]), 3),
          p_value = c(format_pval(diff_est[4]), format_pval(ratio_est[4]), format_pval(rmtl_est[4])),
          stringsAsFactors = FALSE
        ) %>%
          gt() %>%
          tab_header(title = "RMST Comparison") %>%
          cols_label(Lower_CI = "Lower 95% CI", Upper_CI = "Upper 95% CI", p_value = "p-value") %>%
          tab_options(table.width = pct(90))
      }, error = function(e) data.frame(Error = e$message) %>% gt())
    })

    # RMST interpretation
    output$rmst_interpretation <- renderUI({
      req(rmst_data(), pkg_available("survRM2"), input$tau)
      df <- rmst_data()
      tryCatch({
        grp_levels <- levels(df$group)
        if (length(grp_levels) != 2) return(NULL)
        arm <- ifelse(df$group == grp_levels[2], 1, 0)
        result <- survRM2::rmst2(df$time, df$event, arm, tau = input$tau)

        diff_val <- result$unadjusted.result[1, 1]
        diff_p <- result$unadjusted.result[1, 4]

        direction <- if (diff_val > 0) paste0("'", grp_levels[2], "' lived longer")
                     else paste0("'", grp_levels[1], "' lived longer")

        interpretation_box(
          paste0("Within ", input$tau, " months, ", direction,
                 " by an average of ", round(abs(diff_val), 1), " months ",
                 "(p = ", format_pval(diff_p), "). ",
                 if (diff_p < 0.05) "This difference is statistically significant."
                 else "This difference is NOT statistically significant."),
          type = if (diff_p < 0.05) "success" else "info"
        )
      }, error = function(e) NULL)
    })

    # RMST plot (KM with shaded area)
    output$rmst_plot <- renderPlot({
      req(rmst_data(), input$tau)
      df <- rmst_data()
      fit <- surv_fit(Surv(time, event) ~ group, data = df)

      p <- ggsurvplot(fit, data = df, palette = onco_palette,
                      pval = TRUE,
                      title = paste0("RMST Visualization (\u03C4 = ", input$tau, " months)"),
                      xlab = "Time (months)", ylab = "Survival Probability",
                      legend.title = input$group_var,
                      xlim = c(0, input$tau),
                      ggtheme = theme_oncodash())

      # Add vertical line at tau
      p$plot <- p$plot +
        geom_vline(xintercept = input$tau, linetype = "dashed", color = "#ef4444", linewidth = 0.8) +
        annotate("text", x = input$tau, y = 0.95,
                 label = paste0("\u03C4 = ", input$tau), hjust = -0.2,
                 color = "#ef4444", fontface = "bold")
      print(p)
    })

    # Download
    output$download_results <- downloadHandler(
      filename = function() paste0("rmst_tau", input$tau, ".txt"),
      content = function(file) {
        df <- rmst_data()
        grp_levels <- levels(df$group)
        arm <- ifelse(df$group == grp_levels[2], 1, 0)
        result <- survRM2::rmst2(df$time, df$event, arm, tau = input$tau)
        capture.output(print(result), file = file)
      }
    )
  })
}
