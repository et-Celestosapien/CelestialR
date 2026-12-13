# ============================================================================
# Module: Correlation Analysis
# ============================================================================

correlationUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Correlation Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("corr_vars_ui")),
        selectInput(ns("corr_method"), "Correlation Method:",
                    choices = c("Pearson" = "pearson",
                                "Spearman" = "spearman",
                                "Kendall" = "kendall")),
        numericInput(ns("sig_level"), "Significance Level:", value = 0.05,
                     min = 0.001, max = 0.1, step = 0.01),
        checkboxInput(ns("show_pvalues"), "Show P-values in Matrix", TRUE),
        checkboxInput(ns("show_scatter"), "Show Scatter Matrix", FALSE),
        hr(),
        downloadButton(ns("download_corr"), "Download Matrix", class = "btn-info btn-sm"),
        downloadButton(ns("download_plot"), "Download Heatmap", class = "btn-info btn-sm")
      ),
      column(9,
        box(
          title = "Correlation Matrix", status = "primary", width = 12,
          withSpinner(gt_output(ns("corr_table")), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Correlation Heatmap", status = "info", width = 12,
          plotOutput(ns("corr_heatmap"), height = "500px")
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("show_scatter")),
          box(
            title = "Scatter Plot Matrix", width = 12,
            withSpinner(plotOutput(ns("scatter_matrix"), height = "600px"),
                        type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Interpretation Guide", status = "info", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          tags$div(
            style = "padding:10px;",
            tags$table(class = "table table-condensed", style = "max-width:500px;",
              tags$thead(tags$tr(tags$th("|r| Range"), tags$th("Strength"))),
              tags$tbody(
                tags$tr(tags$td("0.00 – 0.19"), tags$td("Very weak")),
                tags$tr(tags$td("0.20 – 0.39"), tags$td("Weak")),
                tags$tr(tags$td("0.40 – 0.59"), tags$td("Moderate")),
                tags$tr(tags$td("0.60 – 0.79"), tags$td("Strong")),
                tags$tr(tags$td("0.80 – 1.00"), tags$td("Very strong"))
              )
            )
          )
        )
      )
    )
  )
}

correlationServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$corr_vars_ui <- renderUI({
      req(dataset())
      num_cols <- get_numeric_cols(dataset())
      selectizeInput(ns("corr_vars"), "Select Variables (2+):",
                     choices = num_cols, multiple = TRUE,
                     options = list(placeholder = "Select numeric variables..."))
    })

    # Compute correlation
    corr_results <- reactive({
      req(dataset(), input$corr_vars, length(input$corr_vars) >= 2)
      df <- dataset()
      selected <- df[, input$corr_vars, drop = FALSE]
      selected <- selected[complete.cases(selected), ]

      # Convert all to numeric
      selected <- as.data.frame(lapply(selected, as.numeric))

      n <- ncol(selected)
      cor_mat <- matrix(NA, n, n, dimnames = list(input$corr_vars, input$corr_vars))
      p_mat <- matrix(NA, n, n, dimnames = list(input$corr_vars, input$corr_vars))

      for (i in seq_len(n)) {
        for (j in seq_len(n)) {
          if (i == j) {
            cor_mat[i, j] <- 1
            p_mat[i, j] <- 0
          } else {
            test <- cor.test(selected[[i]], selected[[j]], method = input$corr_method)
            cor_mat[i, j] <- test$estimate
            p_mat[i, j] <- test$p.value
          }
        }
      }

      list(cor = cor_mat, p = p_mat, data = selected)
    })

    # Correlation table
    output$corr_table <- render_gt({
      req(corr_results())
      res <- corr_results()
      cor_df <- as.data.frame(round(res$cor, 3))

      if (isTRUE(input$show_pvalues)) {
        p_mat <- res$p
        for (i in seq_len(nrow(cor_df))) {
          for (j in seq_len(ncol(cor_df))) {
            if (i != j) {
              p_val <- p_mat[i, j]
              star <- if (p_val < 0.001) "***" else if (p_val < 0.01) "**" else if (p_val < 0.05) "*" else ""
              cor_df[i, j] <- paste0(round(res$cor[i, j], 3), star)
            }
          }
        }
      }

      cor_df$Variable <- rownames(cor_df)
      cor_df <- cor_df[, c("Variable", setdiff(names(cor_df), "Variable"))]

      cor_df %>%
        gt() %>%
        tab_header(
          title = paste(tools::toTitleCase(input$corr_method), "Correlation Matrix"),
          subtitle = "* p<0.05, ** p<0.01, *** p<0.001"
        ) %>%
        tab_options(table.width = pct(100))
    })

    # Heatmap reactive
    corr_plot_obj <- reactive({
      req(corr_results())
      require_packages_ui("corrplot")
      res <- corr_results()
      theme_colors <- get_theme_colors(current_theme())
      
      # For corrplot, we need to handle margins and colors
      colors <- if (current_theme() == "dark") {
        colorRampPalette(c("#f87171", "#1e293b", "#a78bfa"))(100)
      } else {
        colorRampPalette(c("#ef4444", "white", "#7c3aed"))(100)
      }
      
      # We return a function that draws the plot because corrplot is base R
      function() {
        corrplot::corrplot(res$cor, method = "color", type = "upper",
                           tl.col = theme_colors$text, tl.srt = 45,
                           addCoef.col = theme_colors$text, number.cex = 0.8,
                           cl.cex = 0.8,
                           col = colors,
                           p.mat = res$p, sig.level = input$sig_level,
                           insig = "cross",
                           title = paste(tools::toTitleCase(input$corr_method), "Correlation Heatmap"),
                           mar = c(0, 0, 2, 0))
      }
    })

    output$corr_heatmap <- renderPlot({
      req(corr_plot_obj())
      corr_plot_obj()()
    })

    # Scatter matrix reactive
    scatter_plot_obj <- reactive({
      req(corr_results(), input$show_scatter)
      require_packages_ui("GGally")
      res <- corr_results()
      accent <- get_theme_colors(current_theme())$accent

      if (ncol(res$data) <= 8) {
        GGally::ggpairs(
          res$data,
          lower = list(continuous = GGally::wrap("points", alpha = 0.4, color = accent)),
          upper = list(continuous = GGally::wrap("cor", size = 4)),
          diag = list(continuous = GGally::wrap("densityDiag", fill = accent, alpha = 0.4))
        ) + theme_celestial(theme = current_theme(), base_size = 10)
      } else {
        NULL
      }
    })

    output$scatter_matrix <- renderPlot({
      req(scatter_plot_obj())
      scatter_plot_obj()
    })

    # Downloads
    output$download_corr <- downloadHandler(
      filename = function() paste0("correlation_", input$corr_method, ".csv"),
      content = function(file) {
        res <- corr_results()
        write.csv(round(res$cor, 4), file)
      }
    )

    output$download_plot <- downloadHandler(
      filename = function() paste0("correlation_heatmap.png"),
      content = function(file) {
        png(file, width = 1200, height = 1200, res = 150)
        corr_plot_obj()()
        dev.off()
      }
    )
  })
}
