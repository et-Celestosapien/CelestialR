# ============================================================================
# Module: Subgroup Analysis (Forest Plot)
# ============================================================================

subgroupUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Subgroup Analysis Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("time_var_ui")),
        uiOutput(ns("event_var_ui")),
        uiOutput(ns("event_target_ui")),
        hr(),
        uiOutput(ns("treatment_var_ui")),
        uiOutput(ns("subgroup_vars_ui")),
        hr(),
        numericInput(ns("plot_height"), "Plot Height (px):", value = 600, min = 400, step = 50),
        hr(),
        downloadButton(ns("download_forest"), "Download Forest Plot", class = "btn-info btn-sm"),
        downloadButton(ns("download_data"), "Download Table", class = "btn-info btn-sm")
      ),
      column(9,
        box(
          title = "Subgroup Forest Plot", status = "primary", width = 12,
          withSpinner(uiOutput(ns("forest_ui")), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Subgroup Analysis Table", status = "info", width = 12,
          withSpinner(gt_output(ns("subgroup_table")), type = 6, color = "#7c3aed"),
          hr(),
          manuscript_panel(ns, "sg_main", "Results text for your manuscript")
        ),
        box(
          title = "Interpretation", status = "info", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          tags$div(style = "padding:10px;",
            tags$ul(
              tags$li(tags$b("HR < 1:"), " Favors the treatment/exposure group."),
              tags$li(tags$b("HR > 1:"), " Favors the control/reference group."),
              tags$li(tags$b("Interaction p-value < 0.05:"), " Suggests the treatment effect differs significantly between subgroup levels (effect modification)."),
              tags$li("If CIs cross 1.0, the effect is not significant in that subgroup."),
              tags$li("Subgroup analyses are exploratory and should be interpreted with caution.")
            )
          )
        )
      )
    )
  )
}

subgroupServer <- function(id, dataset, current_theme) {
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
    output$treatment_var_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("treatment_var"), "Treatment/Exposure Variable (Binary):", choices = fac_cols)
    })
    output$subgroup_vars_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectizeInput(ns("subgroup_vars"), "Subgroup Variables:", choices = fac_cols, multiple = TRUE)
    })

    # Compute subgroup HRs
    subgroup_results <- reactive({
      req(dataset(), input$time_var, input$event_var, input$event_target,
          input$treatment_var, input$subgroup_vars)

      df <- as.data.frame(dataset())
      df$time <- as.numeric(df[[input$time_var]])
      df$event <- ifelse(df[[input$event_var]] == input$event_target, 1, 0)
      df$treatment <- as.factor(df[[input$treatment_var]])

      results <- list()
      errors <- character(0)

      tryCatch({
        fit_overall <- coxph(Surv(time, event) ~ treatment, data = df)
        s <- summary(fit_overall)
        results[["Overall"]] <- data.frame(
          Subgroup = "Overall",
          Level = "All Patients",
          N = nrow(df[complete.cases(df[, c("time", "event", "treatment")]), ]),
          Events = sum(df$event, na.rm = TRUE),
          HR = round(s$conf.int[1, 1], 2),
          Lower = round(s$conf.int[1, 3], 2),
          Upper = round(s$conf.int[1, 4], 2),
          p_value = s$coefficients[1, 5],
          Interaction_p = NA,
          stringsAsFactors = FALSE
        )
      }, error = function(e) {
        errors <<- c(errors, paste("Overall model:", e$message))
      })

      for (sg_var in input$subgroup_vars) {
        tryCatch({
          df_sg <- df[!is.na(df[[sg_var]]), ]
          sg_levels <- levels(as.factor(df_sg[[sg_var]]))

          int_form <- as.formula(paste("Surv(time, event) ~ treatment *", sg_var))
          int_fit <- coxph(int_form, data = df_sg)
          int_test <- anova(int_fit)
          int_p <- tail(int_test$`Pr(>|Chi|)`, 1)

          for (lvl in sg_levels) {
            df_sub <- df_sg[df_sg[[sg_var]] == lvl, ]
            df_sub <- df_sub[complete.cases(df_sub[, c("time", "event", "treatment")]), ]

            if (nrow(df_sub) < 5) next

            tryCatch({
              fit_sub <- coxph(Surv(time, event) ~ treatment, data = df_sub)
              s <- summary(fit_sub)

              results[[paste(sg_var, lvl)]] <- data.frame(
                Subgroup = sg_var,
                Level = lvl,
                N = nrow(df_sub),
                Events = sum(df_sub$event),
                HR = round(s$conf.int[1, 1], 2),
                Lower = round(s$conf.int[1, 3], 2),
                Upper = round(s$conf.int[1, 4], 2),
                p_value = s$coefficients[1, 5],
                Interaction_p = int_p,
                stringsAsFactors = FALSE
              )
            }, error = function(e) {
              errors <<- c(errors, paste(sg_var, lvl, ":", e$message))
            })
          }
        }, error = function(e) {
          errors <<- c(errors, paste("Interaction", sg_var, ":", e$message))
        })
      }

      if (length(errors) > 0) {
        showNotification(
          paste("Subgroup analysis warnings:", paste(head(errors, 3), collapse = "; ")),
          type = "warning", duration = 8
        )
      }
      validate(need(length(results) > 0, "Could not fit any subgroup models. Check variables and sample size."))
      do.call(rbind, results)
    })

    # Forest plot reactive
    forest_plot_obj <- reactive({
      req(subgroup_results())
      sg <- subgroup_results()
      colors <- get_theme_colors(current_theme())
      
      display_rows <- list()
      last_sg <- ""
      for (i in seq_len(nrow(sg))) {
        if (sg$Subgroup[i] != last_sg && sg$Subgroup[i] != "Overall") {
          display_rows[[length(display_rows) + 1]] <- data.frame(
            label = sg$Subgroup[i], HR = NA, Lower = NA, Upper = NA,
            N = NA, p_value = NA, Interaction_p = sg$Interaction_p[i],
            is_header = TRUE, stringsAsFactors = FALSE
          )
          last_sg <- sg$Subgroup[i]
        }
        display_rows[[length(display_rows) + 1]] <- data.frame(
          label = if(sg$Subgroup[i] == "Overall") "Overall" else paste0("  ", sg$Level[i]), 
          HR = sg$HR[i], Lower = sg$Lower[i], Upper = sg$Upper[i],
          N = sg$N[i], p_value = sg$p_value[i],
          Interaction_p = if (sg$Subgroup[i] != "Overall") sg$Interaction_p[i] else NA,
          is_header = (sg$Subgroup[i] == "Overall"), stringsAsFactors = FALSE
        )
      }
      dd <- do.call(rbind, display_rows)
      dd$y <- rev(seq_len(nrow(dd)))
      header_y <- max(dd$y) + 1.5

      p_left <- ggplot(dd, aes(y = y)) +
        geom_text(aes(x = 0, label = label, fontface = ifelse(is_header, "bold", "plain")),
                  hjust = 0, size = 4, color = colors$text) +
        annotate("text", x = 0, y = header_y, label = "Subgroup", fontface = "bold", hjust = 0, size = 5, color = colors$text) +
        scale_y_continuous(limits = c(0.5, header_y + 0.5), expand = c(0, 0)) +
        scale_x_continuous(limits = c(0, 1)) + theme_void()

      p_mid <- ggplot(dd, aes(y = y)) +
        geom_vline(xintercept = 1, linetype = "dashed", color = colors$text_muted) +
        geom_errorbarh(aes(xmin = Lower, xmax = Upper), height = 0.2, color = colors$text) +
        geom_point(aes(x = HR), shape = 15, size = 3.5, color = colors$accent, na.rm = TRUE) +
        annotate("text", x = 1, y = header_y, label = "Hazard Ratio", fontface = "bold", size = 5, color = colors$text) +
        scale_x_log10() + scale_y_continuous(limits = c(0.5, header_y + 0.5), expand = c(0, 0)) +
        theme_classic(base_size = 14) + theme_oncodash(theme = current_theme()) +
        theme(axis.line.y = element_blank(), axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.title.y = element_blank())

      dd$hr_text <- ifelse(is.na(dd$HR), "", sprintf("%.2f (%.2f-%.2f)", dd$HR, dd$Lower, dd$Upper))
      p_right <- ggplot(dd, aes(y = y)) +
        geom_text(aes(x = 0, label = hr_text), hjust = 0, size = 4, color = colors$text) +
        annotate("text", x = 0, y = header_y, label = "HR (95% CI)", fontface = "bold", hjust = 0, size = 5, color = colors$text) +
        scale_y_continuous(limits = c(0.5, header_y + 0.5), expand = c(0, 0)) +
        scale_x_continuous(limits = c(0, 1)) + theme_void()

      p_left + p_mid + p_right + plot_layout(widths = c(1.2, 2, 1.2)) & theme(plot.background = element_rect(fill = "transparent", color = NA))
    })

    output$forest_ui <- renderUI({
      plotOutput(ns("forest_plot"), height = paste0(input$plot_height, "px"))
    })

    output$forest_plot <- renderPlot({
      req(forest_plot_obj())
      forest_plot_obj()
    })

    # Subgroup table
    output$subgroup_table <- render_gt({
      req(subgroup_results())
      subgroup_results() %>% gt() %>% tab_header(title = "Subgroup Analysis Results") %>% tab_options(table.width = pct(100))
    })

    # Downloads
    output$download_forest <- downloadHandler(
      filename = function() "subgroup_forest.png",
      content = function(file) ggsave(file, plot = forest_plot_obj(), width = 14, height = input$plot_height / 100, dpi = 300)
    )
    output$download_data <- downloadHandler(
      filename = function() "subgroup_analysis.csv",
      content = function(file) write.csv(subgroup_results(), file, row.names = FALSE)
    )

    bind_manuscript_panel(output, "sg_main", reactive({
      req(subgroup_results())
      subgroup_manuscript(subgroup_results(), treatment_var = input$treatment_var)
    }), "subgroup_manuscript.txt")
  })
}
