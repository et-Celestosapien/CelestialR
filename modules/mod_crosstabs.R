# ============================================================================
# Module: Cross-Tabulations (SPSS Crosstabs-style, batch processing)
# ============================================================================

crosstabsUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Cross-Tabulation Settings", status = "primary", solidHeader = TRUE, width = 3,
        tabsetPanel(
          id = ns("ct_mode"),
          tabPanel("Single", icon = icon("table"),
            br(),
            uiOutput(ns("row_var_ui")),
            uiOutput(ns("col_var_ui"))
          ),
          tabPanel("Batch", icon = icon("layer-group"),
            br(),
            tags$div(class = "batch-select-row",
              actionLink(ns("ct_all_row"), "All categorical → rows", class = "batch-link"),
              tags$br(),
              actionLink(ns("ct_all_col"), "All categorical → columns", class = "batch-link"),
              tags$span(" | "),
              actionLink(ns("ct_clear"), "Clear", class = "batch-link")
            ),
            uiOutput(ns("row_vars_ui")),
            uiOutput(ns("col_vars_ui")),
            tags$p(class = "text-muted", style = "font-size: 11px;",
                   "Runs every row × column pair in one pass (skips identical variables).")
          )
        ),
        hr(),
        uiOutput(ns("layer_var_ui")),
        hr(),
        h5("Cell Display"),
        checkboxInput(ns("show_row_pct"), "Observed + row %", TRUE),
        checkboxInput(ns("show_col_pct"), "Column % table", FALSE),
        checkboxInput(ns("show_total_pct"), "Total % table", FALSE),
        checkboxInput(ns("show_expected"), "Expected counts", FALSE),
        checkboxInput(ns("show_residuals"), "Standardized residuals", FALSE),
        checkboxInput(ns("include_missing"), "Include missing as category", FALSE),
        hr(),
        h5("Charts"),
        checkboxInput(ns("show_chart"), "Bar chart", TRUE),
        selectInput(ns("chart_type"), "Bar chart style:",
                    choices = c("Grouped (dodge)" = "dodge",
                                "Stacked" = "stack",
                                "100% stacked" = "fill")),
        checkboxInput(ns("show_heatmap"), "Heatmap", FALSE),
        checkboxInput(ns("show_mosaic"), "Mosaic plot", FALSE),
        hr(),
        h5("Association Tests"),
        checkboxGroupInput(ns("stats_tests"), "Tests to run:",
          choices = c(
            "Pearson Chi-Square" = "chi",
            "Likelihood Ratio Chi-Square" = "lr",
            "Fisher's Exact Test" = "fisher",
            "Cramér's V" = "cramer",
            "Phi (2×2 only)" = "phi",
            "Odds Ratio (2×2 only)" = "or"
          ),
          selected = c("chi", "cramer")
        ),
        analysis_controls(ns)
      ),
      column(9,
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Single'", ns("ct_mode")),
          uiOutput(ns("single_results_ui"))
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Batch'", ns("ct_mode")),
          uiOutput(ns("batch_summary_ui")),
          uiOutput(ns("batch_results_ui"))
        )
      )
    )
  )
}

crosstabsServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    ct_opts <- reactive({
      list(
        show_row_pct = isTRUE(input$show_row_pct),
        show_col_pct = isTRUE(input$show_col_pct),
        show_total_pct = isTRUE(input$show_total_pct),
        show_expected = isTRUE(input$show_expected),
        show_residuals = isTRUE(input$show_residuals),
        include_missing = isTRUE(input$include_missing)
      )
    })

    cat_cols <- reactive({
      req(dataset())
      fac <- get_factor_cols(dataset())
      if (length(fac) > 0) fac else names(dataset())
    })

    output$row_var_ui <- renderUI({
      req(cat_cols())
      selectInput(ns("row_var"), "Row variable:", choices = cat_cols())
    })

    output$col_var_ui <- renderUI({
      req(cat_cols())
      selectInput(ns("col_var"), "Column variable:", choices = cat_cols())
    })

    output$row_vars_ui <- renderUI({
      req(cat_cols())
      selectizeInput(ns("row_vars"), "Row variables:",
                     choices = cat_cols(), multiple = TRUE)
    })

    output$col_vars_ui <- renderUI({
      req(cat_cols())
      selectizeInput(ns("col_vars"), "Column variables:",
                     choices = cat_cols(), multiple = TRUE)
    })

    output$layer_var_ui <- renderUI({
      req(dataset())
      selectInput(ns("layer_var"), "Layer / split (optional):",
                  choices = c("None", get_factor_cols(dataset())))
    })

    observeEvent(input$ct_all_row, {
      req(cat_cols())
      updateSelectizeInput(session, "row_vars", selected = cat_cols())
    })
    observeEvent(input$ct_all_col, {
      req(cat_cols())
      updateSelectizeInput(session, "col_vars", selected = cat_cols())
    })
    observeEvent(input$ct_clear, {
      updateSelectizeInput(session, "row_vars", selected = character(0))
      updateSelectizeInput(session, "col_vars", selected = character(0))
    })

    observeEvent(input$reset_module, {
      updateSelectInput(session, "row_var", selected = character(0))
      updateSelectInput(session, "col_var", selected = character(0))
      updateSelectizeInput(session, "row_vars", selected = character(0))
      updateSelectizeInput(session, "col_vars", selected = character(0))
      updateSelectInput(session, "layer_var", selected = "None")
    })

    # ===================== SINGLE MODE =====================
    single_analysis <- reactive({
      req(dataset(), input$row_var, input$col_var)
      if (input$row_var == input$col_var) {
        showNotification("Row and column variables must be different.", type = "warning")
        return(NULL)
      }
      layer <- input$layer_var
      tests <- input$stats_tests %||% c("chi", "cramer")
      opts <- ct_opts()
      if (is.null(layer) || layer == "None") {
        list(Overall = run_crosstab_pair(
          dataset(), input$row_var, input$col_var, opts, tests
        ))
      } else {
        df <- dataset()
        layers <- sort(unique(na.omit(df[[layer]])))
        res <- list()
        for (lv in as.character(layers)) {
          sub <- df[df[[layer]] == lv & !is.na(df[[layer]]), , drop = FALSE]
          res[[paste0(layer, " = ", lv)]] <- run_crosstab_pair(
            sub, input$row_var, input$col_var, opts, tests
          )
        }
        res
      }
    }) %>% bindEvent(input$run_analysis)

    output$single_results_ui <- renderUI({
      req(single_analysis())
      tagList(
        lapply(names(single_analysis()), function(layer_name) {
          res <- single_analysis()[[layer_name]]
          req(res)
          rv <- res$row_var
          cv <- res$col_var
          lid <- make.names(paste(layer_name, rv, cv))
          tagList(
            if (length(single_analysis()) > 1) {
              tags$h4(icon("layer-group"), " ", layer_name)
            },
            ct_result_boxes(ns, lid, rv, cv, res, input)
          )
        })
      )
    })

    # ===================== BATCH MODE =====================
    batch_analysis <- reactive({
      req(dataset(), input$row_vars, input$col_vars)
      run_crosstab_batch(
        dataset(), input$row_vars, input$col_vars,
        layer_var = input$layer_var,
        opts = ct_opts(),
        tests = input$stats_tests %||% c("chi", "cramer")
      )
    }) %>% bindEvent(input$run_analysis)

    batch_summary <- reactive({
      req(batch_analysis())
      batch_crosstab_summary(batch_analysis())
    })

    output$batch_summary_ui <- renderUI({
      req(batch_summary())
      box(
        title = sprintf("Batch summary — %d comparison(s)", nrow(batch_summary())),
        status = "info", width = 12,
        tags$p(class = "text-muted",
               "SPSS Crosstabs equivalent: all row × column pairs with association tests in one table."),
        table_controls(ns, "ct_batch"),
        div(id = ns("cont_ct_batch"),
          withSpinner(gt_output(ns("batch_summary_table")), type = 6, color = CELESTIAL_COLORS$primary)
        ),
        hr(),
        manuscript_panel(ns, "ct_batch_ms", "Results text for your manuscript")
      )
    })

    output$batch_summary_table <- render_gt({
      req(batch_summary())
      batch_summary() %>%
        gt() %>%
        tab_header(title = "Cross-Tabulation Batch Summary") %>%
        tab_options(table.width = pct(100))
    })

    output$dl_tbl_ct_batch <- downloadHandler(
      filename = function() "crosstabs_batch_summary.csv",
      content = function(file) write.csv(batch_summary(), file, row.names = FALSE)
    )

    bind_manuscript_panel(output, "ct_batch_ms", reactive({
      req(batch_analysis())
      crosstab_batch_manuscript(batch_analysis())
    }), "crosstabs_manuscript.txt")

    output$batch_results_ui <- renderUI({
      req(batch_analysis())
      tagList(
        lapply(names(batch_analysis()), function(pair_name) {
          parts <- strsplit(pair_name, " × ", fixed = TRUE)[[1]]
          rv <- parts[1]
          cv <- parts[2]
          layer_results <- batch_analysis()[[pair_name]]
          box(
            title = paste("Crosstab:", pair_name), status = "primary",
            width = 12, collapsible = TRUE,
            lapply(names(layer_results), function(layer_name) {
              res <- layer_results[[layer_name]]
              if (is.null(res)) return(NULL)
              lid <- make.names(paste(pair_name, layer_name))
              tagList(
                if (length(layer_results) > 1) tags$h5(layer_name),
                ct_result_boxes(ns, lid, rv, cv, res, input)
              )
            })
          )
        })
      )
    })

    # ===================== SHARED RENDERING =====================
    observe({
      analyses <- list()
      mode <- input$ct_mode %||% "Single"
      if (mode == "Single" && !is.null(single_analysis())) {
        for (ln in names(single_analysis())) {
          res <- single_analysis()[[ln]]
          if (!is.null(res)) {
            key <- make.names(paste(ln, res$row_var, res$col_var))
            analyses[[key]] <- list(res = res, layer = ln)
          }
        }
      } else if (mode == "Batch" && !is.null(batch_analysis())) {
        for (pair_name in names(batch_analysis())) {
          for (ln in names(batch_analysis()[[pair_name]])) {
            res <- batch_analysis()[[pair_name]][[ln]]
            if (!is.null(res)) {
              key <- make.names(paste(pair_name, ln))
              analyses[[key]] <- list(res = res, layer = ln)
            }
          }
        }
      }
      req(length(analyses) > 0)

      for (lid in names(analyses)) {
        local({
          id <- lid
          entry <- analyses[[id]]
          res <- entry$res
          layer_name <- entry$layer
          rv <- res$row_var
          cv <- res$col_var
          ct <- res$ct

          output[[paste0("tbl_ct_", id)]] <- render_gt({
            res$counts %>%
              gt() %>%
              tab_header(title = paste("Observed:", rv, "×", cv)) %>%
              tab_options(table.width = pct(100))
          })

          output[[paste0("tbl_colpct_", id)]] <- render_gt({
            req(res$col_pct)
            res$col_pct %>%
              gt() %>%
              tab_header(title = "Column percentages") %>%
              tab_options(table.width = pct(100))
          })

          output[[paste0("tbl_totalpct_", id)]] <- render_gt({
            req(res$total_pct)
            res$total_pct %>%
              gt() %>%
              tab_header(title = "Total percentages") %>%
              tab_options(table.width = pct(100))
          })

          output[[paste0("tbl_expected_", id)]] <- render_gt({
            req(res$expected)
            res$expected %>%
              gt() %>%
              tab_header(title = "Expected counts") %>%
              tab_options(table.width = pct(100))
          })

          output[[paste0("tbl_residuals_", id)]] <- render_gt({
            req(res$residuals)
            res$residuals %>%
              gt() %>%
              tab_header(title = "Standardized residuals") %>%
              tab_options(table.width = pct(100))
          })

          output[[paste0("tbl_tests_", id)]] <- render_gt({
            req(res$tests)
            display_tests <- res$tests[, !names(res$tests) %in% "P_raw", drop = FALSE]
            display_tests %>%
              gt() %>%
              tab_header(title = "Association tests") %>%
              tab_options(table.width = pct(100))
          })

          output[[paste0("interpret_", id)]] <- renderUI({
            req(res$assumptions)
            chi_row <- if (!is.null(res$tests)) {
              res$tests[res$tests$Test == "Pearson Chi-Square", , drop = FALSE]
            } else NULL
            msgs <- list(
              interpretation_box(
                res$assumptions$message,
                if (isTRUE(res$assumptions$ok)) "success" else "warning"
              )
            )
            if (!is.null(chi_row) && nrow(chi_row) > 0) {
              p_raw <- test_p_raw(chi_row[1, , drop = FALSE])
              if (!is.na(p_raw)) {
                sig <- p_raw < 0.05
                sig_text <- if (sig) {
                  sprintf("Significant association between %s and %s (p = %s).",
                          rv, cv, chi_row$P[1])
                } else {
                  sprintf("No significant association between %s and %s (p = %s).",
                          rv, cv, chi_row$P[1])
                }
                msgs[[2]] <- interpretation_box(sig_text, if (sig) "success" else "info")
              }
            }
            tagList(msgs)
          })

          ms_id <- paste0("ct_ms_", id)
          bind_manuscript_panel(output, ms_id, reactive({
            crosstab_manuscript(res, layer_name = layer_name)
          }), paste0("crosstab_", rv, "_", cv, "_manuscript.txt"))

          output[[paste0("bar_", id)]] <- renderPlot({
            req(input$show_chart)
            ct_long <- crosstab_chart_data(ct, rv, cv)
            pos <- input$chart_type %||% "dodge"
            p <- ggplot(ct_long, aes(x = Row, y = Freq, fill = Column)) +
              geom_col(position = pos, alpha = 0.85) +
              scale_fill_manual(values = onco_palette) +
              labs(title = paste(rv, "by", cv), x = rv, y = "Count", fill = cv) +
              theme_celestial(current_theme()) +
              theme(axis.text.x = element_text(angle = 45, hjust = 1))
            if (pos == "dodge") {
              p <- p + geom_text(aes(label = Freq),
                                 position = position_dodge(width = 0.9),
                                 vjust = -0.3, size = 3,
                                 color = get_theme_colors(current_theme())$text)
            }
            p
          }, bg = "transparent")

          output[[paste0("heatmap_", id)]] <- renderPlot({
            req(input$show_heatmap)
            ct_long <- crosstab_chart_data(ct, rv, cv)
            ggplot(ct_long, aes(x = Column, y = Row, fill = Freq)) +
              geom_tile(color = "white") +
              geom_text(aes(label = Freq), color = "white", fontface = "bold") +
              scale_fill_gradient(low = "#c7d2fe", high = CELESTIAL_COLORS$primary) +
              labs(title = paste(rv, "×", cv), x = cv, y = rv) +
              theme_celestial(current_theme(), show_grid = FALSE)
          }, bg = "transparent")

          output[[paste0("mosaic_", id)]] <- renderPlot({
            req(input$show_mosaic)
            mosaicplot(ct, main = paste(rv, "×", cv),
                       color = onco_palette[seq_len(ncol(ct))],
                       las = 1, border = "white")
          }, bg = "transparent")

          output[[paste0("dl_tbl_ct_", id)]] <- downloadHandler(
            filename = function() paste0("crosstab_", rv, "_", cv, ".csv"),
            content = function(file) write.csv(as.data.frame.matrix(ct), file)
          )

          output[[paste0("dl_plt_bar_", id)]] <- downloadHandler(
            filename = function() paste0("crosstab_bar_", rv, "_", cv, ".png"),
            content = function(file) {
              ct_long <- crosstab_chart_data(ct, rv, cv)
              p <- ggplot(ct_long, aes(x = Row, y = Freq, fill = Column)) +
                geom_col(position = "dodge") +
                scale_fill_manual(values = onco_palette) +
                labs(title = paste(rv, "by", cv)) +
                theme_celestial(current_theme())
              ggsave(file, p, width = 10, height = 6, bg = "transparent")
            }
          )

          output[[paste0("dl_plt_heatmap_", id)]] <- downloadHandler(
            filename = function() paste0("crosstab_heatmap_", rv, "_", cv, ".png"),
            content = function(file) {
              ct_long <- crosstab_chart_data(ct, rv, cv)
              p <- ggplot(ct_long, aes(x = Column, y = Row, fill = Freq)) +
                geom_tile() + scale_fill_gradient(low = "#c7d2fe", high = CELESTIAL_COLORS$primary) +
                labs(title = paste(rv, "×", cv)) + theme_celestial(current_theme())
              ggsave(file, p, width = 8, height = 6, bg = "transparent")
            }
          )

          output[[paste0("dl_plt_mosaic_", id)]] <- downloadHandler(
            filename = function() paste0("crosstab_mosaic_", rv, "_", cv, ".png"),
            content = function(file) {
              png(file, width = 10, height = 8, units = "in", res = 300)
              par(bg = "white")
              mosaicplot(ct, main = paste(rv, "×", cv),
                         color = onco_palette[seq_len(ncol(ct))],
                         las = 1, border = "white")
              dev.off()
            }
          )
        })
      }
    })
  })
}

#' Build output boxes for one crosstab result
ct_result_boxes <- function(ns, id, row_var, col_var, res, input) {
  tagList(
    box(
      title = "Frequency table", status = "primary", width = 12,
      table_controls(ns, paste0("ct_", id)),
      div(id = ns(paste0("cont_ct_", id)),
        withSpinner(gt_output(ns(paste0("tbl_ct_", id))), type = 6, color = CELESTIAL_COLORS$primary)
      ),
      if (isTRUE(input$show_col_pct)) {
        tagList(hr(), gt_output(ns(paste0("tbl_colpct_", id))))
      },
      if (isTRUE(input$show_total_pct)) {
        tagList(hr(), gt_output(ns(paste0("tbl_totalpct_", id))))
      },
      if (isTRUE(input$show_expected)) {
        tagList(hr(), gt_output(ns(paste0("tbl_expected_", id))))
      },
      if (isTRUE(input$show_residuals)) {
        tagList(hr(), gt_output(ns(paste0("tbl_residuals_", id))))
      }
    ),
    box(
      title = "Statistical tests", status = "success", width = 12,
      withSpinner(gt_output(ns(paste0("tbl_tests_", id))), type = 6, color = CELESTIAL_COLORS$primary),
      uiOutput(ns(paste0("interpret_", id))),
      hr(),
      manuscript_panel(ns, paste0("ct_ms_", id), "Results text for your manuscript")
    ),
    if (isTRUE(input$show_chart)) {
      box(
        title = "Bar chart", status = "info", width = 6,
        plotOutput(ns(paste0("bar_", id)), height = "380px"),
        plot_controls(ns, paste0("bar_", id), "Bar Chart")
      )
    },
    if (isTRUE(input$show_heatmap)) {
      box(
        title = "Heatmap", status = "info", width = 6,
        plotOutput(ns(paste0("heatmap_", id)), height = "380px"),
        plot_controls(ns, paste0("heatmap_", id), "Heatmap")
      )
    },
    if (isTRUE(input$show_mosaic)) {
      box(
        title = "Mosaic plot", width = 12,
        plotOutput(ns(paste0("mosaic_", id)), height = "400px"),
        plot_controls(ns, paste0("mosaic_", id), "Mosaic Plot")
      )
    }
  )
}
