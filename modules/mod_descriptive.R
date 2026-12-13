# ============================================================================
# Module: Descriptive Statistics (Frequencies, Descriptives, Explore)
# SPSS-style analyses with batch processing across many variables at once.
# ============================================================================

descriptiveUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Descriptive Settings", status = "primary",
        solidHeader = TRUE, width = 3,
        tabsetPanel(
          id = ns("desc_tabs"),
          tabPanel("Freq", icon = icon("list-ol"),
            br(),
            tags$div(class = "batch-select-row",
              actionLink(ns("freq_all_cat"), "All categorical", class = "batch-link"),
              tags$span(" | "),
              actionLink(ns("freq_clear"), "Clear", class = "batch-link")
            ),
            uiOutput(ns("freq_vars_ui")),
            checkboxInput(ns("freq_show_table"), "Frequency tables", TRUE),
            checkboxInput(ns("freq_show_chart"), "Bar charts", TRUE),
            checkboxInput(ns("freq_show_pie"), "Pie charts", FALSE),
            checkboxInput(ns("freq_valid_pct_chart"), "Chart uses valid %", FALSE)
          ),
          tabPanel("Desc", icon = icon("calculator"),
            br(),
            tags$div(class = "batch-select-row",
              actionLink(ns("desc_all_num"), "All numeric", class = "batch-link"),
              tags$span(" | "),
              actionLink(ns("desc_clear"), "Clear", class = "batch-link")
            ),
            uiOutput(ns("desc_vars_ui")),
            uiOutput(ns("desc_group_ui")),
            tags$p(class = "text-muted", style = "font-size: 11px;",
                   "Batch: select many variables — one combined table, optional group split."),
            checkboxGroupInput(ns("desc_stats"), "Statistics to include:",
              choices = c(
                "Mean, SD, SEM" = "basic",
                "Variance, Sum" = "varsum",
                "Min, Max, Range" = "minmax",
                "Median, IQR" = "median_iqr",
                "Percentiles (5–95)" = "percentiles",
                "Skewness & Kurtosis" = "skew",
                "CV %" = "cv",
                "95% CI for mean" = "ci"
              ),
              selected = c("basic", "minmax", "median_iqr", "skew"),
              inline = FALSE
            ),
            checkboxInput(ns("desc_show_plots"), "Batch distribution plots", TRUE),
            selectInput(ns("desc_plot_type"), "Plot style:",
                        choices = c("Histogram" = "hist", "Density" = "density",
                                    "Histogram + density" = "both"))
          ),
          tabPanel("Explore", icon = icon("search"),
            br(),
            tags$div(class = "batch-select-row",
              actionLink(ns("explore_all_num"), "All numeric", class = "batch-link"),
              tags$span(" | "),
              actionLink(ns("explore_clear"), "Clear", class = "batch-link")
            ),
            uiOutput(ns("explore_vars_ui")),
            uiOutput(ns("explore_group_ui")),
            tags$p(class = "text-muted", style = "font-size: 11px;",
                   "Batch explore runs plots & tests for every selected variable."),
            checkboxInput(ns("explore_qq"), "Q-Q plots", TRUE),
            checkboxInput(ns("explore_box"), "Box plots", TRUE),
            checkboxInput(ns("explore_violin"), "Violin plots (grouped)", FALSE),
            checkboxInput(ns("explore_density"), "Density overlay on histogram", TRUE),
            checkboxInput(ns("explore_normality"), "Normality test battery", TRUE),
            checkboxInput(ns("explore_outliers"), "Outlier report (1.5×IQR)", TRUE),
            checkboxInput(ns("explore_stem"), "Stem-and-leaf display", FALSE),
            checkboxInput(ns("explore_levene"), "Levene's test (when grouped)", TRUE)
          )
        ),
        analysis_controls(ns)
      ),
      column(9,
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Freq'", ns("desc_tabs")),
          uiOutput(ns("freq_results_ui"))
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Desc'", ns("desc_tabs")),
          box(
            title = "Descriptive Statistics (batch summary)", status = "primary", width = 12,
            table_controls(ns, "desc_main"),
            div(id = ns("cont_desc_main"),
              withSpinner(gt_output(ns("desc_table")), type = 6, color = "#7c3aed")
            ),
            manuscript_panel(ns, "desc_main"),
            conditionalPanel(
              condition = sprintf("input['%s'] == true", ns("desc_show_plots")),
              hr(),
              plotOutput(ns("desc_batch_plot"), height = "420px"),
              plot_controls(ns, "desc_batch", "Batch Plots")
            )
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Explore'", ns("desc_tabs")),
          uiOutput(ns("explore_manuscript_ui")),
          uiOutput(ns("explore_batch_outliers_ui")),
          uiOutput(ns("explore_results_ui"))
        )
      )
    )
  )
}

descriptiveServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

  desc_opts <- reactive({
    sel <- input$desc_stats %||% character(0)
    list(
      digits = 2,
      show_variance = "varsum" %in% sel,
      show_sum = "varsum" %in% sel,
      show_minmax = "minmax" %in% sel,
      show_median = "median_iqr" %in% sel,
      show_iqr = "median_iqr" %in% sel,
      show_percentiles = "percentiles" %in% sel,
      percentiles = c(5, 10, 25, 50, 75, 90, 95),
      show_skew = "skew" %in% sel,
      show_cv = "cv" %in% sel,
      show_ci = "ci" %in% sel,
      include_basic = "basic" %in% sel
    )
  })

  # --- Dynamic UI ---
  output$freq_vars_ui <- renderUI({
    req(dataset())
    selectizeInput(ns("freq_vars"), "Variables to analyze:",
                   choices = names(dataset()), multiple = TRUE)
  })

  output$desc_vars_ui <- renderUI({
    req(dataset())
    selectizeInput(ns("desc_vars"), "Numeric variables:",
                   choices = get_numeric_cols(dataset()), multiple = TRUE)
  })

  output$desc_group_ui <- renderUI({
    req(dataset())
    selectInput(ns("desc_group"), "Split by group (optional):",
                choices = c("None", get_factor_cols(dataset())))
  })

  output$explore_vars_ui <- renderUI({
    req(dataset())
    selectizeInput(ns("explore_vars"), "Variables to explore:",
                   choices = get_numeric_cols(dataset()), multiple = TRUE)
  })

  output$explore_group_ui <- renderUI({
    req(dataset())
    selectInput(ns("explore_group"), "Group by (optional):",
                choices = c("None", get_factor_cols(dataset())))
  })

  # --- Batch quick-select ---
  observeEvent(input$freq_all_cat, {
    req(dataset())
    updateSelectizeInput(session, "freq_vars",
                         selected = get_factor_cols(dataset()))
  })
  observeEvent(input$freq_clear, {
    updateSelectizeInput(session, "freq_vars", selected = character(0))
  })
  observeEvent(input$desc_all_num, {
    req(dataset())
    updateSelectizeInput(session, "desc_vars", selected = get_numeric_cols(dataset()))
  })
  observeEvent(input$desc_clear, {
    updateSelectizeInput(session, "desc_vars", selected = character(0))
  })
  observeEvent(input$explore_all_num, {
    req(dataset())
    updateSelectizeInput(session, "explore_vars", selected = get_numeric_cols(dataset()))
  })
  observeEvent(input$explore_clear, {
    updateSelectizeInput(session, "explore_vars", selected = character(0))
  })

  observeEvent(input$reset_module, {
    updateSelectizeInput(session, "freq_vars", selected = character(0))
    updateSelectizeInput(session, "desc_vars", selected = character(0))
    updateSelectInput(session, "desc_group", selected = "None")
    updateSelectizeInput(session, "explore_vars", selected = character(0))
    updateSelectInput(session, "explore_group", selected = "None")
  })

  # ===================== FREQUENCIES =====================
  freq_analysis <- reactive({
    req(dataset(), input$freq_vars)
    results <- list()
    for (v in input$freq_vars) {
      tbl <- freq_table(dataset()[[v]])
      results[[v]] <- list(
        table = tbl,
        missing_n = attr(tbl, "missing_n"),
        valid_n = attr(tbl, "valid_n"),
        total_n = attr(tbl, "total_n")
      )
    }
    results
  }) %>% bindEvent(input$run_analysis)

  output$freq_results_ui <- renderUI({
    req(freq_analysis())
    tagList(
      box(
        title = sprintf("Batch frequencies — %d variable(s)", length(freq_analysis())),
        status = "info", width = 12, collapsible = TRUE, collapsed = FALSE,
        tags$p(class = "text-muted",
               "SPSS Frequencies equivalent: run tables and charts for all selected variables in one pass."),
        manuscript_panel(ns, "freq_batch", "Results text for your manuscript")
      ),
      lapply(names(freq_analysis()), function(v) {
        info <- freq_analysis()[[v]]
        box(
          title = paste("Frequency:", v), status = "primary", width = 12,
          collapsible = TRUE,
          tags$p(style = "font-size: 12px; color: #64748b;",
                 sprintf("N = %d | Valid = %d | Missing = %d",
                         info$total_n, info$valid_n, info$missing_n)),
          manuscript_panel(ns, paste0("freq_", make.names(v)), "Results text for this variable"),
          if (isTRUE(input$freq_show_table)) {
            tagList(
              table_controls(ns, paste0("freq_", make.names(v))),
              div(id = ns(paste0("cont_freq_", make.names(v))),
                gt_output(ns(paste0("tbl_freq_", make.names(v))))
              ),
              hr()
            )
          },
          fluidRow(
            column(6,
              if (isTRUE(input$freq_show_chart)) {
                tagList(
                  plotOutput(ns(paste0("bar_freq_", make.names(v))), height = "300px"),
                  plot_controls(ns, paste0("bar_", make.names(v)), "Bar Chart")
                )
              }
            ),
            column(6,
              if (isTRUE(input$freq_show_pie)) {
                tagList(
                  plotOutput(ns(paste0("pie_freq_", make.names(v))), height = "300px"),
                  plot_controls(ns, paste0("pie_", make.names(v)), "Pie Chart")
                )
              }
            )
          )
        )
      })
    )
  })

  observe({
    req(freq_analysis())
    res <- freq_analysis()
    use_valid <- isTRUE(input$freq_valid_pct_chart)
    for (v in names(res)) {
      local({
        var_name <- v
        df_freq <- res[[var_name]]$table
        output[[paste0("tbl_freq_", make.names(var_name))]] <- render_gt({
          df_freq %>% gt() %>%
            tab_header(title = paste("Frequencies:", var_name)) %>%
            tab_options(table.width = pct(100))
        })
        output[[paste0("bar_freq_", make.names(var_name))]] <- renderPlot({
          df_plot <- df_freq[df_freq$Value != "(Missing)", , drop = FALSE]
          y_col <- if (use_valid) "Valid_Percent" else "Percent"
          y_lab <- if (use_valid) "Valid %" else "Percent"
          df_plot$Value <- factor(df_plot$Value, levels = df_plot$Value)
          ggplot(df_plot, aes(x = Value, y = .data[[y_col]])) +
            geom_col(fill = CELESTIAL_COLORS$primary, alpha = 0.85) +
            labs(title = paste("Distribution:", var_name), x = "Category", y = y_lab) +
            theme_celestial(current_theme())
        }, bg = "transparent")
        output[[paste0("pie_freq_", make.names(var_name))]] <- renderPlot({
          df_plot <- df_freq[df_freq$Value != "(Missing)", , drop = FALSE]
          ggplot(df_plot, aes(x = "", y = Frequency, fill = Value)) +
            geom_col(width = 1, color = "white", linewidth = 0.5) +
            coord_polar(theta = "y") + theme_void() +
            theme(
              legend.position = "right",
              legend.text = element_text(
                color = if (current_theme() == "dark") "#f1f5f9" else "#0f172a"
              ),
              plot.background = element_rect(fill = "transparent", color = NA)
            )
        }, bg = "transparent")
        output[[paste0("dl_tbl_freq_", make.names(var_name))]] <- downloadHandler(
          filename = function() paste0("freq_table_", var_name, ".csv"),
          content = function(file) write.csv(df_freq, file, row.names = FALSE)
        )
        output[[paste0("dl_plt_bar_", make.names(var_name))]] <- downloadHandler(
          filename = function() paste0("freq_bar_", var_name, ".png"),
          content = function(file) {
            p <- ggplot(df_freq, aes(x = Value, y = Frequency)) +
              geom_col(fill = CELESTIAL_COLORS$primary) + labs(title = var_name) +
              theme_celestial(current_theme())
            ggsave(file, p, width = 8, height = 6, bg = "transparent")
          }
        )
        ms_id <- paste0("freq_", make.names(var_name))
        bind_manuscript_panel(output, ms_id, reactive({
          req(freq_analysis())
          info <- freq_analysis()[[var_name]]
          freq_manuscript(info$table, var_name, info$total_n, info$valid_n, info$missing_n)
        }), paste0("freq_", var_name, "_manuscript.txt"))
      })
    }
  })

  # ===================== DESCRIPTIVES =====================
  desc_results <- reactive({
    req(dataset(), input$desc_vars)
    describe_batch(dataset(), input$desc_vars, input$desc_group, desc_opts())
  }) %>% bindEvent(input$run_analysis)

  output$desc_table <- render_gt({
    req(desc_results())
    title <- if (!is.null(input$desc_group) && input$desc_group != "None") {
      paste("Descriptive Statistics by", input$desc_group)
    } else {
      "Descriptive Statistics — batch summary"
    }
    desc_results() %>% gt() %>%
      tab_header(title = title) %>%
      tab_options(table.width = pct(100))
  })

  bind_manuscript_panel(output, "freq_batch", reactive({
    req(freq_analysis())
    blocks <- lapply(names(freq_analysis()), function(v) {
      info <- freq_analysis()[[v]]
      freq_manuscript(info$table, v, info$total_n, info$valid_n, info$missing_n)
    })
    ms_paragraphs(
      "Categorical variables were summarized using frequencies and valid percentages.",
      paste(unlist(blocks), collapse = " ")
    )
  }), "frequencies_manuscript.txt")

  bind_manuscript_panel(output, "desc_main", reactive({
    req(desc_results())
    desc_batch_manuscript(desc_results(), input$desc_group)
  }), "descriptives_manuscript.txt")

  output$explore_manuscript_ui <- renderUI({
    req(explore_analysis())
    box(
      title = "Explore — manuscript results", status = "success", width = 12,
      collapsible = TRUE,
      manuscript_panel(ns, "explore_batch", "Combined results text")
    )
  })

  bind_manuscript_panel(output, "explore_batch", reactive({
    req(explore_analysis())
    grp <- input$explore_group
    blocks <- lapply(names(explore_analysis()), function(v) {
      dat <- explore_analysis()[[v]]
      explore_manuscript(v, dat$normality, dat$outliers, dat$levene, grp)
    })
    ms_paragraphs(
      "Distributional assumptions and data quality were assessed for continuous variables.",
      paste(unlist(blocks), collapse = "\n\n")
    )
  }), "explore_manuscript.txt")

  output$desc_batch_plot <- renderPlot({
    req(desc_results(), input$desc_show_plots, dataset(), input$desc_vars)
    df <- dataset()
    vars <- input$desc_vars
    group_col <- input$desc_group
    plot_df <- bind_rows(lapply(vars, function(v) {
      if (!is.null(group_col) && group_col != "None" && group_col %in% names(df)) {
        data.frame(
          value = as.numeric(df[[v]]),
          variable = v,
          group = as.factor(df[[group_col]]),
          stringsAsFactors = FALSE
        )
      } else {
        data.frame(
          value = as.numeric(df[[v]]),
          variable = v,
          group = "All",
          stringsAsFactors = FALSE
        )
      }
    })) %>% filter(!is.na(value))

    ptype <- input$desc_plot_type %||% "hist"
    p <- ggplot(plot_df, aes(x = value))
    if (ptype == "hist") {
      p <- p + geom_histogram(fill = CELESTIAL_COLORS$primary, color = "white",
                              bins = 25, alpha = 0.85)
    } else if (ptype == "density") {
      p <- p + geom_density(fill = CELESTIAL_COLORS$primary, alpha = 0.5,
                            color = CELESTIAL_COLORS$primary)
    } else {
      p <- p +
        geom_histogram(aes(y = after_stat(density)), fill = CELESTIAL_COLORS$primary,
                       color = "white", bins = 25, alpha = 0.6) +
        geom_density(color = CELESTIAL_COLORS$danger, linewidth = 1)
    }

    if (!is.null(group_col) && group_col != "None" && length(unique(plot_df$group)) > 1) {
      p <- p + facet_grid(group ~ variable, scales = "free")
    } else {
      p <- p + facet_wrap(~ variable, scales = "free", ncol = min(3, length(vars)))
    }
    p + labs(x = NULL, y = NULL, title = "Batch distribution overview") +
      theme_celestial(current_theme(), show_grid = FALSE)
  }, bg = "transparent")

  output$dl_tbl_desc_main <- downloadHandler(
    filename = function() "descriptive_statistics_batch.csv",
    content = function(file) write.csv(desc_results(), file, row.names = FALSE)
  )

  output$dl_plt_desc_batch <- downloadHandler(
    filename = function() "descriptive_batch_plots.png",
    content = function(file) {
      req(desc_results(), dataset(), input$desc_vars)
      # Re-render via stored reactive plot is awkward; rebuild minimal version
      df <- dataset()
      vars <- input$desc_vars
      plot_df <- bind_rows(lapply(vars, function(v) {
        data.frame(value = as.numeric(df[[v]]), variable = v, stringsAsFactors = FALSE)
      })) %>% filter(!is.na(value))
      p <- ggplot(plot_df, aes(x = value)) +
        geom_histogram(fill = CELESTIAL_COLORS$primary, bins = 25) +
        facet_wrap(~ variable, scales = "free") +
        theme_celestial(current_theme())
      ggsave(file, p, width = 10, height = 8, bg = "transparent")
    }
  )

  # ===================== EXPLORE =====================
  explore_analysis <- reactive({
    req(dataset(), input$explore_vars)
    df <- dataset()
    grp <- input$explore_group
    has_group <- !is.null(grp) && grp != "None" && grp %in% names(df)
    results <- list()
    for (v in input$explore_vars) {
      x <- df[[v]]
      results[[v]] <- list(
        data = suppressWarnings(as.numeric(x)),
        group = if (has_group) as.factor(df[[grp]]) else NULL,
        normality = if (isTRUE(input$explore_normality)) normality_battery(x) else NULL,
        outliers = if (isTRUE(input$explore_outliers)) outlier_table(x, v) else NULL,
        levene = if (isTRUE(input$explore_levene) && has_group) {
          levene_result(df, v, grp)
        } else NULL,
        stem = if (isTRUE(input$explore_stem)) stem_leaf_lines(x, v) else NULL
      )
    }
    results
  }) %>% bindEvent(input$run_analysis)

  output$explore_batch_outliers_ui <- renderUI({
    req(explore_analysis())
    if (!isTRUE(input$explore_outliers)) return(NULL)
    tables <- lapply(explore_analysis(), function(x) x$outliers)
    tables <- tables[!sapply(tables, is.null)]
    if (length(tables) == 0) return(NULL)
    box(
      title = "Batch outlier summary (1.5×IQR rule)", status = "warning", width = 12,
      collapsible = TRUE,
      table_controls(ns, "explore_outliers"),
      div(id = ns("cont_explore_outliers"),
        gt_output(ns("explore_outliers_table"))
      )
    )
  })

  output$explore_outliers_table <- render_gt({
    req(explore_analysis(), input$explore_outliers)
    tables <- lapply(explore_analysis(), function(x) x$outliers)
    tables <- tables[!sapply(tables, is.null)]
    req(length(tables) > 0)
    bind_rows(tables) %>% gt() %>% tab_options(table.width = pct(100))
  })

  output$dl_tbl_explore_outliers <- downloadHandler(
    filename = function() "explore_outliers_batch.csv",
    content = function(file) {
      tables <- lapply(explore_analysis(), function(x) x$outliers)
      write.csv(bind_rows(tables[!sapply(tables, is.null)]), file, row.names = FALSE)
    }
  )

  output$explore_results_ui <- renderUI({
    req(explore_analysis())
    tagList(
      box(
        title = sprintf("Batch explore — %d variable(s)", length(explore_analysis())),
        status = "info", width = 12, collapsible = TRUE, collapsed = TRUE,
        tags$p(class = "text-muted",
               "SPSS Explore equivalent: histograms, Q-Q, box plots, normality tests, and outliers per variable.")
      ),
      lapply(names(explore_analysis()), function(v) {
        box(
          title = paste("Explore:", v), status = "primary", width = 12,
          collapsible = TRUE,
          fluidRow(
            column(6,
              plotOutput(ns(paste0("hist_explore_", make.names(v))), height = "300px"),
              plot_controls(ns, paste0("hist_", make.names(v)), "Histogram")
            ),
            column(6,
              if (isTRUE(input$explore_qq)) {
                tagList(
                  plotOutput(ns(paste0("qq_explore_", make.names(v))), height = "300px"),
                  plot_controls(ns, paste0("qq_", make.names(v)), "Q-Q Plot")
                )
              }
            )
          ),
          fluidRow(
            column(12,
              if (isTRUE(input$explore_box) || isTRUE(input$explore_violin)) {
                tagList(
                  plotOutput(ns(paste0("box_explore_", make.names(v))), height = "260px"),
                  plot_controls(ns, paste0("box_", make.names(v)), "Distribution Plot")
                )
              }
            )
          ),
          if (isTRUE(input$explore_stem)) {
            tags$pre(style = "font-size: 11px; max-height: 200px; overflow-y: auto;",
                     textOutput(ns(paste0("stem_", make.names(v))), inline = TRUE))
          },
          if (isTRUE(input$explore_normality)) {
            tagList(
              hr(),
              table_controls(ns, paste0("norm_", make.names(v))),
              div(id = ns(paste0("cont_norm_", make.names(v))),
                gt_output(ns(paste0("tbl_norm_", make.names(v))))
              ),
              uiOutput(ns(paste0("norm_interpret_", make.names(v))))
            )
          },
          if (isTRUE(input$explore_levene) &&
              !is.null(input$explore_group) && input$explore_group != "None") {
            tagList(
              hr(),
              gt_output(ns(paste0("tbl_levene_", make.names(v))))
            )
          },
          manuscript_panel(ns, paste0("explore_", make.names(v)), "Results text for this variable")
        )
      })
    )
  })

  observe({
    req(explore_analysis())
    res <- explore_analysis()
    df <- dataset()
    grp <- input$explore_group
    has_group <- !is.null(grp) && grp != "None" && grp %in% names(df)

    for (v in names(res)) {
      local({
        var_name <- v
        dat <- res[[var_name]]
        x_num <- dat$data
        x_clean <- x_num[!is.na(x_num)]

        output[[paste0("hist_explore_", make.names(var_name))]] <- renderPlot({
          p <- ggplot(data.frame(x = x_clean), aes(x = x)) +
            geom_histogram(fill = CELESTIAL_COLORS$primary, color = "white", bins = 30, alpha = 0.85)
          if (isTRUE(input$explore_density)) {
            p <- p + geom_density(aes(y = after_stat(count)), alpha = 0.35,
                                  fill = CELESTIAL_COLORS$info, color = NA)
          }
          p + labs(title = paste("Histogram:", var_name), x = var_name, y = "Count") +
            theme_celestial(current_theme())
        }, bg = "transparent")

        output[[paste0("qq_explore_", make.names(var_name))]] <- renderPlot({
          req(input$explore_qq)
          ggplot(data.frame(x = x_clean), aes(sample = x)) +
            stat_qq(color = CELESTIAL_COLORS$primary) +
            stat_qq_line(color = CELESTIAL_COLORS$danger) +
            labs(title = paste("Q-Q Plot:", var_name)) +
            theme_celestial(current_theme())
        }, bg = "transparent")

        output[[paste0("box_explore_", make.names(var_name))]] <- renderPlot({
          req(input$explore_box || input$explore_violin)
          if (has_group && (isTRUE(input$explore_violin) || isTRUE(input$explore_box))) {
            plot_df <- data.frame(
              x = x_num,
              group = dat$group,
              stringsAsFactors = FALSE
            ) %>% filter(!is.na(x), !is.na(group))
            p <- ggplot(plot_df, aes(x = group, y = x, fill = group))
            if (isTRUE(input$explore_violin)) {
              p <- p + geom_violin(alpha = 0.6, color = NA) +
                geom_boxplot(width = 0.15, alpha = 0.8, outlier.color = CELESTIAL_COLORS$danger)
            } else {
              p <- p + geom_boxplot(alpha = 0.7, outlier.color = CELESTIAL_COLORS$danger)
            }
            p + labs(title = paste("By group:", var_name), x = grp, y = var_name) +
              theme_celestial(current_theme()) + theme(legend.position = "none")
          } else {
            ggplot(data.frame(x = x_clean), aes(x = x, y = 1)) +
              geom_boxplot(fill = CELESTIAL_COLORS$primary, alpha = 0.5,
                           color = CELESTIAL_COLORS$primary,
                           outlier.color = CELESTIAL_COLORS$danger) +
              labs(title = paste("Box Plot:", var_name), x = var_name, y = "") +
              theme_celestial(current_theme()) +
              theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
          }
        }, bg = "transparent")

        output[[paste0("stem_", make.names(var_name))]] <- renderText({
          req(dat$stem)
          paste(dat$stem, collapse = "\n")
        })

        output[[paste0("tbl_norm_", make.names(var_name))]] <- render_gt({
          req(dat$normality)
          display_norm <- dat$normality[, !names(dat$normality) %in% "P_raw", drop = FALSE]
          display_norm %>% gt() %>%
            tab_header(title = paste("Normality tests:", var_name)) %>%
            tab_options(table.width = pct(100))
        })

          output[[paste0("norm_interpret_", make.names(var_name))]] <- renderUI({
            req(dat$normality)
            p_vals <- if ("P_raw" %in% names(dat$normality)) {
              suppressWarnings(as.numeric(dat$normality$P_raw))
            } else {
              suppressWarnings(as.numeric(dat$normality$P))
            }
            p_vals <- p_vals[!is.na(p_vals)]
            if (length(p_vals) == 0) return(NULL)
            normal_votes <- sum(p_vals > 0.05, na.rm = TRUE)
            total_tests <- length(p_vals)
            is_normal <- normal_votes >= ceiling(total_tests / 2)
            msg <- sprintf(
              "%d of %d tests suggest %s normality (α = 0.05).",
              normal_votes, total_tests,
              if (is_normal) "no significant deviation from" else "significant deviation from"
            )
            interpretation_box(msg, if (is_normal) "success" else "warning")
          })

          ms_id <- paste0("explore_", make.names(var_name))
          bind_manuscript_panel(output, ms_id, reactive({
            req(explore_analysis())
            dat <- explore_analysis()[[var_name]]
            explore_manuscript(var_name, dat$normality, dat$outliers, dat$levene, grp)
          }), paste0("explore_", var_name, "_manuscript.txt"))

        output[[paste0("tbl_levene_", make.names(var_name))]] <- render_gt({
          req(dat$levene)
          dat$levene %>% gt() %>%
            tab_header(title = paste("Levene's test:", var_name)) %>%
            tab_options(table.width = pct(100))
        })

        output[[paste0("dl_plt_hist_", make.names(var_name))]] <- downloadHandler(
          filename = function() paste0("hist_", var_name, ".png"),
          content = function(file) {
            p <- ggplot(data.frame(x = x_clean), aes(x = x)) +
              geom_histogram(fill = CELESTIAL_COLORS$primary, color = "white") +
              labs(title = var_name) + theme_celestial(current_theme())
            ggsave(file, p, width = 8, height = 6, bg = "transparent")
          }
        )
        output[[paste0("dl_plt_qq_", make.names(var_name))]] <- downloadHandler(
          filename = function() paste0("qq_", var_name, ".png"),
          content = function(file) {
            p <- ggplot(data.frame(x = x_clean), aes(sample = x)) +
              stat_qq() + stat_qq_line() + labs(title = var_name) +
              theme_celestial(current_theme())
            ggsave(file, p, width = 8, height = 6, bg = "transparent")
          }
        )
        output[[paste0("dl_plt_box_", make.names(var_name))]] <- downloadHandler(
          filename = function() paste0("box_", var_name, ".png"),
          content = function(file) {
            p <- ggplot(data.frame(x = x_clean, y = 1), aes(x = x, y = y)) +
              geom_boxplot(fill = CELESTIAL_COLORS$primary) +
              labs(title = var_name) + theme_celestial(current_theme())
            ggsave(file, p, width = 8, height = 6, bg = "transparent")
          }
        )
      })
    }
  })
  })
}
