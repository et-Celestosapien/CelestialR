# ============================================================================
# Module: Cross-Tabulations (Chi-square, Fisher, Cramér's V)
# ============================================================================

crosstabsUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Cross-Tabulation Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("row_var_ui")),
        uiOutput(ns("col_var_ui")),
        hr(),
        h5("Display Options"),
        checkboxInput(ns("show_row_pct"), "Row Percentages", TRUE),
        checkboxInput(ns("show_col_pct"), "Column Percentages", FALSE),
        checkboxInput(ns("show_total_pct"), "Total Percentages", FALSE),
        checkboxInput(ns("show_expected"), "Expected Counts", FALSE),
        hr(),
        checkboxInput(ns("show_chart"), "Show Grouped Bar Chart", TRUE),
        checkboxInput(ns("show_mosaic"), "Show Mosaic Plot", FALSE),
        hr(),
        h5("Statistical Tests"),
        checkboxGroupInput(ns("stats_tests"), "Tests to Run:",
                           choices = c("Pearson Chi-Square" = "chi",
                                       "Fisher's Exact Test" = "fisher",
                                       "Cramér's V" = "cramer"),
                           selected = c("chi", "cramer")),
        analysis_controls(ns)
      ),
      column(9,
        box(
          title = "Frequency Table", status = "primary", width = 12,
          table_controls(ns, "ct_main"),
          div(id = ns("cont_ct_main"),
            withSpinner(gt_output(ns("crosstab_table")), type = 6, color = ONCODASH_COLORS$primary)
          )
        ),
        box(
          title = "Statistical Tests", status = "success", width = 12,
          withSpinner(gt_output(ns("test_table")), type = 6, color = ONCODASH_COLORS$primary),
          uiOutput(ns("test_interpretation"))
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_chart")),
          box(
            title = "Visualization", status = "info", width = 12,
            plotOutput(ns("bar_chart"), height = "400px"),
            plot_controls(ns, "bar", "Grouped Bar Chart")
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_mosaic")),
          box(
            title = "Mosaic Plot", width = 12,
            plotOutput(ns("mosaic_plot"), height = "400px"),
            plot_controls(ns, "mosaic", "Mosaic Plot")
          )
        )
      )
    )
  )
}

crosstabsServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$row_var_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      all_cols <- names(dataset())
      choices <- if (length(fac_cols) > 0) fac_cols else all_cols
      selectInput(ns("row_var"), "Row Variable:", choices = choices)
    })

    output$col_var_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      all_cols <- names(dataset())
      choices <- if (length(fac_cols) > 0) fac_cols else all_cols
      selectInput(ns("col_var"), "Column Variable:", choices = choices)
    })

    ct_data <- reactive({
      req(dataset(), input$row_var, input$col_var)
      df <- dataset()
      row_vals <- as.factor(df[[input$row_var]])
      col_vals <- as.factor(df[[input$col_var]])
      table(row_vals, col_vals, dnn = c(input$row_var, input$col_var))
    }) %>% bindEvent(input$run_analysis)

    # Cross-tabulation table
    output$crosstab_table <- render_gt({
      req(ct_data())
      ct <- ct_data()
      ct_df <- as.data.frame.matrix(ct)
      ct_df$Total <- rowSums(ct)

      if (isTRUE(input$show_row_pct)) {
        for (col in colnames(ct_df)[colnames(ct_df) != "Total"]) {
          ct_df[[paste0(col, " (%)")]] <- paste0(
            ct_df[[col]], " (",
            round(ct_df[[col]] / ct_df$Total * 100, 1), "%)"
          )
        }
        raw_cols <- colnames(ct)
        pct_cols <- paste0(raw_cols, " (%)")
        keep_cols <- c(pct_cols, "Total")
        ct_df <- ct_df[, keep_cols, drop = FALSE]
        names(ct_df) <- c(colnames(ct), "Total")
      }

      ct_df <- cbind(data.frame(Category = rownames(ct_df), stringsAsFactors = FALSE), ct_df)
      total_row <- c("Total", colSums(ct), sum(ct))
      ct_df <- rbind(ct_df, total_row)

      ct_df %>%
        gt() %>%
        tab_header(
          title = paste("Cross-Tabulation:", input$row_var, "×", input$col_var)
        ) %>%
        tab_options(table.width = pct(100))
    })

    # Statistical tests
    output$test_table <- render_gt({
      req(ct_data(), input$stats_tests)
      ct <- ct_data()
      tests <- list()

      # Pearson Chi-Square
      if ("chi" %in% input$stats_tests) {
        tryCatch({
          chi <- chisq.test(ct)
          tests[["chi"]] <- data.frame(
            Test = "Pearson Chi-Square",
            Statistic = round(chi$statistic, 3),
            df = chi$parameter,
            p_value = chi$p.value,
            stringsAsFactors = FALSE
          )
        }, error = function(e) NULL)
      }

      # Fisher's Exact
      if ("fisher" %in% input$stats_tests) {
        tryCatch({
          fisher <- fisher.test(ct, simulate.p.value = (max(dim(ct)) > 2))
          tests[["fisher"]] <- data.frame(
            Test = "Fisher's Exact Test",
            Statistic = NA,
            df = NA,
            p_value = fisher$p.value,
            stringsAsFactors = FALSE
          )
        }, error = function(e) NULL)
      }

      # Cramer's V
      if ("cramer" %in% input$stats_tests) {
        tryCatch({
          n <- sum(ct)
          k <- min(dim(ct))
          chi_val <- chisq.test(ct)$statistic
          cramers_v <- sqrt(chi_val / (n * (k - 1)))
          tests[["cramer"]] <- data.frame(
            Test = "Cramér's V (Effect Size)",
            Statistic = round(cramers_v, 3),
            df = NA,
            p_value = NA,
            stringsAsFactors = FALSE
          )
        }, error = function(e) NULL)
      }

      if (length(tests) == 0) return(NULL)

      do.call(rbind, tests) %>%
        gt() %>%
        tab_header(title = "Statistical Results Summary") %>%
        fmt(columns = "p_value", fns = function(x) format_pval(x)) %>%
        tab_options(table.width = pct(100))
    })

    output$test_interpretation <- renderUI({
      req(ct_data(), input$stats_tests)
      ct <- ct_data()
      chi <- chisq.test(ct)
      expected_counts <- chi$expected
      small_cells <- sum(expected_counts < 5)
      total_cells <- length(expected_counts)
      pct_small <- (small_cells / total_cells) * 100
      
      msg_type <- "info"
      msg_text <- ""
      
      if (small_cells > 0) {
        msg_type <- "warning"
        msg_text <- sprintf("%d cells (%.1f%%) have expected counts less than 5. ", small_cells, pct_small)
        if (pct_small > 20) {
          msg_text <- paste0(msg_text, "Pearson Chi-Square assumptions are violated. Fisher's Exact Test is highly recommended.")
        } else {
          msg_text <- paste0(msg_text, "Proceed with caution using Chi-Square.")
        }
      } else {
        msg_type <- "success"
        msg_text <- "All expected cell counts are >= 5. Pearson Chi-Square assumptions are satisfied."
      }
      
      # Significance Interpretation
      p_val <- chi$p.value
      sig_text <- if(p_val < 0.05) {
        sprintf("There is a significant association between %s and %s (p = %s).", 
                input$row_var, input$col_var, format_pval(p_val))
      } else {
        sprintf("No significant association was found between %s and %s (p = %s).", 
                input$row_var, input$col_var, format_pval(p_val))
      }
      
      tagList(
        interpretation_box(msg_text, msg_type),
        interpretation_box(sig_text, if(p_val < 0.05) "success" else "info")
      )
    })

    # Bar chart reactive
    bar_chart_obj <- reactive({
      req(ct_data())
      ct <- ct_data()
      ct_long <- as.data.frame(ct)
      names(ct_long) <- c("Row", "Column", "Freq")

      ggplot(ct_long, aes(x = Row, y = Freq, fill = Column)) +
        geom_col(position = "dodge", alpha = 0.85) +
        geom_text(aes(label = Freq), position = position_dodge(width = 0.9),
                  vjust = -0.3, size = 3.5, color = get_theme_colors(current_theme())$text) +
        scale_fill_manual(values = onco_palette) +
        labs(title = paste(input$row_var, "by", input$col_var),
             x = input$row_var, y = "Count", fill = input$col_var) +
        theme_oncodash(theme = current_theme()) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    })

    output$bar_chart <- renderPlot({
      req(bar_chart_obj())
      bar_chart_obj()
    }, bg = "transparent")

    # Mosaic plot
    output$mosaic_plot <- renderPlot({
      req(ct_data())
      par(bg = "transparent")
      mosaicplot(ct_data(), main = paste(input$row_var, "×", input$col_var),
                 color = onco_palette[seq_len(ncol(ct_data()))],
                 las = 1, border = "white")
    }, bg = "transparent")

    # Downloads
    output$dl_tbl_ct_main <- downloadHandler(
      filename = function() paste0("crosstab_", input$row_var, "_", input$col_var, ".csv"),
      content = function(file) write.csv(as.data.frame.matrix(ct_data()), file)
    )

    output$dl_plt_bar <- downloadHandler(
      filename = function() paste0("crosstab_bar_", input$row_var, "_", input$col_var, ".png"),
      content = function(file) {
        ggsave(file, plot = bar_chart_obj(), width = 10, height = 6, dpi = 300)
      }
    )
    
    output$dl_plt_mosaic <- downloadHandler(
      filename = function() paste0("crosstab_mosaic_", input$row_var, "_", input$col_var, ".png"),
      content = function(file) {
        png(file, width = 10, height = 8, units = "in", res = 300)
        par(bg = "white") # Use white for export
        mosaicplot(ct_data(), main = paste(input$row_var, "×", input$col_var),
                   color = onco_palette[seq_len(ncol(ct_data()))],
                   las = 1, border = "white")
        dev.off()
      }
    )
  })
}
