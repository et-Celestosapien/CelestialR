# ============================================================================
# Module: Study Design — CONSORT Flow Diagram & Randomized-Arm Balance
# ============================================================================

studyDesignUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Arm Balance (Table 1)", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("arm_var_ui")),
        uiOutput(ns("balance_vars_ui")),
        analysis_controls(ns)
      ),
      column(9,
        box(
          title = "Randomized-Arm Balance", status = "primary", width = 12,
          table_controls(ns, "balance"),
          div(id = ns("cont_balance"),
            withSpinner(gt_output(ns("balance_table")), type = 6, color = "#7c3aed")
          )
        )
      )
    ),
    fluidRow(
      box(
        title = "CONSORT Flow Diagram", status = "info", solidHeader = TRUE, width = 3,
        numericInput(ns("n_assessed"), "Assessed for Eligibility:", value = 100, min = 0),
        numericInput(ns("n_excluded"), "Excluded:", value = 10, min = 0),
        numericInput(ns("n_randomized"), "Randomized:", value = 90, min = 0),
        hr(),
        textInput(ns("arm1_label"), "Arm 1 Label:", value = "Arm A"),
        numericInput(ns("n_arm1"), "Allocated to Arm 1:", value = 45, min = 0),
        numericInput(ns("n_arm1_lost"), "Arm 1 Lost to Follow-up:", value = 3, min = 0),
        numericInput(ns("n_arm1_analyzed"), "Arm 1 Analyzed:", value = 42, min = 0),
        hr(),
        textInput(ns("arm2_label"), "Arm 2 Label:", value = "Arm B"),
        numericInput(ns("n_arm2"), "Allocated to Arm 2:", value = 45, min = 0),
        numericInput(ns("n_arm2_lost"), "Arm 2 Lost to Follow-up:", value = 4, min = 0),
        numericInput(ns("n_arm2_analyzed"), "Arm 2 Analyzed:", value = 41, min = 0),
        actionButton(ns("draw_flow"), "Draw Diagram", class = "btn-success btn-block", icon = icon("play"))
      ),
      column(9,
        box(
          title = "Flow Diagram", status = "info", width = 12,
          plot_controls(ns, "consort", "CONSORT Diagram"),
          withSpinner(plotOutput(ns("consort_plot"), height = "650px"), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Manuscript Results", status = "success", width = 12,
          manuscript_panel(ns, "sd_main", "Results text for your manuscript")
        )
      )
    )
  )
}

studyDesignServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$arm_var_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("arm_var"), "Randomized Arm Variable:", choices = fac_cols)
    })
    output$balance_vars_ui <- renderUI({
      req(dataset())
      selectizeInput(ns("balance_vars"), "Baseline Covariates:", choices = names(dataset()), multiple = TRUE)
    })

    balance_data <- reactive({
      req(dataset(), input$arm_var, input$balance_vars)
      df <- as.data.frame(dataset())
      df %>% dplyr::select(dplyr::all_of(c(input$arm_var, input$balance_vars)))
    }) %>% bindEvent(input$run_analysis)

    balance_tbl <- reactive({
      req(balance_data())
      require_packages_ui("gtsummary")
      tryCatch({
        gtsummary::tbl_summary(balance_data(), by = dplyr::all_of(input$arm_var)) %>%
          gtsummary::add_p()
      }, error = function(e) {
        showNotification(paste("Balance table failed:", e$message), type = "error")
        NULL
      })
    })

    output$balance_table <- render_gt({
      req(balance_tbl())
      balance_tbl() %>% gtsummary::as_gt()
    })

    output$dl_tbl_balance <- downloadHandler(
      filename = function() "arm_balance.csv",
      content = function(file) {
        req(balance_tbl())
        write.csv(gtsummary::as_tibble(balance_tbl()), file, row.names = FALSE)
      }
    )

    # --- CONSORT flow diagram ---
    flow_counts <- reactive({
      list(
        assessed = input$n_assessed, excluded = input$n_excluded, randomized = input$n_randomized,
        arm1_label = input$arm1_label, n_arm1 = input$n_arm1, n_arm1_lost = input$n_arm1_lost, n_arm1_analyzed = input$n_arm1_analyzed,
        arm2_label = input$arm2_label, n_arm2 = input$n_arm2, n_arm2_lost = input$n_arm2_lost, n_arm2_analyzed = input$n_arm2_analyzed
      )
    }) %>% bindEvent(input$draw_flow, ignoreNULL = FALSE)

    consort_plot_obj <- reactive({
      fc <- flow_counts()
      colors <- get_theme_colors(current_theme())

      box_df <- data.frame(
        x = c(5, 5, 2.5, 7.5, 2.5, 7.5),
        y = c(10, 8, 6, 6, 3, 3),
        label = c(
          sprintf("Assessed for Eligibility\n(n = %d)", fc$assessed),
          sprintf("Randomized\n(n = %d)\nExcluded (n = %d)", fc$randomized, fc$excluded),
          sprintf("Allocated to %s\n(n = %d)\nLost to follow-up (n = %d)", fc$arm1_label, fc$n_arm1, fc$n_arm1_lost),
          sprintf("Allocated to %s\n(n = %d)\nLost to follow-up (n = %d)", fc$arm2_label, fc$n_arm2, fc$n_arm2_lost),
          sprintf("Analyzed\n(n = %d)", fc$n_arm1_analyzed),
          sprintf("Analyzed\n(n = %d)", fc$n_arm2_analyzed)
        ),
        stringsAsFactors = FALSE
      )

      half_h <- 0.7
      gap <- 0.03
      arrows_df <- data.frame(
        x    = c(5,                5,               5,               2.5,             7.5),
        xend = c(5,                2.5,             7.5,             2.5,             7.5),
        y    = c(10 - half_h - gap, 8 - half_h - gap, 8 - half_h - gap, 6 - half_h - gap, 6 - half_h - gap),
        yend = c(8 + half_h + gap,  6 + half_h + gap, 6 + half_h + gap, 3 + half_h + gap, 3 + half_h + gap)
      )

      ggplot() +
        geom_rect(data = box_df, aes(xmin = x - 1.6, xmax = x + 1.6, ymin = y - 0.7, ymax = y + 0.7),
                  fill = colors$bg %||% "#f5f3ff", color = colors$accent %||% "#7c3aed", linewidth = 0.8) +
        geom_text(data = box_df, aes(x = x, y = y, label = label), size = 3.6, color = colors$text %||% "#1f2937", lineheight = 0.95) +
        geom_segment(data = arrows_df, aes(x = x, xend = xend, y = y, yend = yend),
                     arrow = arrow(length = unit(0.2, "cm")), color = colors$text_muted %||% "#6b7280") +
        xlim(0.5, 9.5) + ylim(1.5, 11) +
        theme_void()
    })

    output$consort_plot <- renderPlot({
      req(consort_plot_obj())
      consort_plot_obj()
    })

    output$dl_plt_consort <- downloadHandler(
      filename = function() "consort_flow_diagram.png",
      content = function(file) ggsave(file, consort_plot_obj(), width = 9, height = 8)
    )

    sd_manuscript_text <- reactive({
      fc <- flow_counts()
      n_per_arm <- NULL
      if (!is.null(balance_data()) && !is.null(input$arm_var)) {
        n_per_arm <- table(balance_data()[[input$arm_var]])
      }
      study_design_manuscript(
        arm_var = input$arm_var,
        n_per_arm = n_per_arm,
        flow = fc
      )
    }) %>% bindEvent(input$draw_flow, ignoreNULL = FALSE)

    bind_manuscript_panel(output, "sd_main", sd_manuscript_text, "study_design_manuscript.txt")
  })
}
