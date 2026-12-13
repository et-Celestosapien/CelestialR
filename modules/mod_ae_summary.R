# ============================================================================
# Module: CTCAE Adverse Event Summary
# ============================================================================

aeSummaryUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "AE Summary Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("ae_term_ui")),
        uiOutput(ns("grade_var_ui")),
        uiOutput(ns("arm_var_ui")),
        hr(),
        tags$small(class = "text-muted",
          "Grade column may contain either raw numbers (1-5) or text like ",
          "'Grade 3' / 'G3' — the numeric grade is extracted automatically."
        ),
        analysis_controls(ns)
      ),
      column(9,
        box(
          title = "AE Incidence by Grade", status = "primary", width = 12,
          table_controls(ns, "ae_incidence"),
          div(id = ns("cont_ae_incidence"),
            withSpinner(gt_output(ns("incidence_table")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Grade ≥ 3 Summary", status = "warning", width = 12,
          table_controls(ns, "ae_highgrade"),
          div(id = ns("cont_ae_highgrade"),
            withSpinner(gt_output(ns("highgrade_table")), type = 6, color = "#7c3aed")
          ),
          uiOutput(ns("arm_comparison_box"))
        ),
        box(
          title = "Severity Distribution", status = "info", width = 12,
          plot_controls(ns, "ae_severity", "Severity Plot"),
          withSpinner(plotOutput(ns("severity_plot"), height = "450px"), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Manuscript Results", status = "success", width = 12,
          manuscript_panel(ns, "ae_main", "Results text for your manuscript")
        )
      )
    )
  )
}

aeSummaryServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$ae_term_ui <- renderUI({
      req(dataset())
      selectInput(ns("ae_term_var"), "AE Term / System Organ Class:", choices = names(dataset()))
    })
    output$grade_var_ui <- renderUI({
      req(dataset())
      selectInput(ns("grade_var"), "CTCAE Grade Variable:", choices = names(dataset()))
    })
    output$arm_var_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("arm_var"), "Treatment Arm (Optional):", choices = c("None", fac_cols))
    })

    ae_data <- reactive({
      req(dataset(), input$ae_term_var, input$grade_var)
      df <- as.data.frame(dataset())
      df$ae_term <- as.factor(df[[input$ae_term_var]])
      df$grade_num <- parse_ctcae_grade(df[[input$grade_var]])
      df$high_grade <- ifelse(!is.na(df$grade_num) & df$grade_num >= 3, 1, 0)
      if (!identical(input$arm_var, "None") && !is.null(input$arm_var)) {
        df$arm <- as.factor(df[[input$arm_var]])
      }
      df[!is.na(df$ae_term) & !is.na(df$grade_num), ]
    }) %>% bindEvent(input$run_analysis)

    output$incidence_table <- render_gt({
      req(ae_data())
      df <- ae_data()
      df %>%
        dplyr::count(ae_term, grade_num, name = "N") %>%
        tidyr::pivot_wider(names_from = grade_num, values_from = N, values_fill = 0,
                            names_prefix = "Grade_") %>%
        gt() %>%
        tab_header(title = "Adverse Event Incidence by Grade")
    })

    output$highgrade_table <- render_gt({
      req(ae_data())
      df <- ae_data()
      df %>%
        dplyr::group_by(ae_term) %>%
        dplyr::summarise(
          N_Total = dplyr::n(),
          N_Grade3plus = sum(high_grade),
          Pct_Grade3plus = round(100 * mean(high_grade), 1),
          .groups = "drop"
        ) %>%
        gt() %>%
        tab_header(title = "Grade ≥ 3 Events by AE Term") %>%
        cols_label(N_Total = "N", N_Grade3plus = "Grade ≥ 3 (N)", Pct_Grade3plus = "Grade ≥ 3 (%)")
    })

    arm_test <- reactive({
      req(ae_data())
      df <- ae_data()
      if (!"arm" %in% names(df)) return(NULL)
      tab <- table(df$arm, df$high_grade)
      if (any(dim(tab) < 2)) return(NULL)
      tryCatch(chisq.test(tab), error = function(e) NULL)
    })

    output$arm_comparison_box <- renderUI({
      req(arm_test())
      at <- arm_test()
      interpretation_box(
        paste0("Grade ≥ 3 event rate by arm (chi-square test): χ² = ",
               round(unname(at$statistic), 2), ", ", format_pval(at$p.value), "."),
        type = if (at$p.value < 0.05) "warning" else "info"
      )
    })

    output$severity_plot <- renderPlot({
      req(ae_data())
      df <- ae_data()
      colors <- get_theme_colors(current_theme())
      ggplot(df, aes(x = ae_term, fill = factor(grade_num))) +
        geom_bar(position = "stack") +
        scale_fill_manual(values = onco_palette, name = "Grade") +
        labs(x = NULL, y = "Number of Events", title = "Adverse Event Severity Distribution") +
        theme_celestial(current_theme()) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))
    })

    output$dl_tbl_ae_incidence <- downloadHandler(
      filename = function() "ae_incidence.csv",
      content = function(file) {
        req(ae_data())
        tbl <- ae_data() %>% dplyr::count(ae_term, grade_num, name = "N")
        write.csv(tbl, file, row.names = FALSE)
      }
    )

    output$dl_tbl_ae_highgrade <- downloadHandler(
      filename = function() "ae_highgrade_summary.csv",
      content = function(file) {
        req(ae_data())
        tbl <- ae_data() %>%
          dplyr::group_by(ae_term) %>%
          dplyr::summarise(N_Total = dplyr::n(), N_Grade3plus = sum(high_grade),
                            Pct_Grade3plus = round(100 * mean(high_grade), 1), .groups = "drop")
        write.csv(tbl, file, row.names = FALSE)
      }
    )

    output$dl_plt_ae_severity <- downloadHandler(
      filename = function() "ae_severity.png",
      content = function(file) {
        req(ae_data())
        df <- ae_data()
        p <- ggplot(df, aes(x = ae_term, fill = factor(grade_num))) +
          geom_bar(position = "stack") +
          scale_fill_manual(values = onco_palette, name = "Grade") +
          labs(x = NULL, y = "Number of Events") +
          theme_celestial(current_theme()) +
          theme(axis.text.x = element_text(angle = 45, hjust = 1))
        ggsave(file, p, width = 10, height = 6)
      }
    )

    ae_manuscript_text <- reactive({
      req(ae_data())
      df <- ae_data()
      ae_summary_manuscript(
        ae_tbl = df,
        high_grade_n = sum(df$high_grade),
        total_n = nrow(df),
        grade_var = input$grade_var,
        arm_test = arm_test()
      )
    }) %>% bindEvent(input$run_analysis, ignoreNULL = FALSE)

    bind_manuscript_panel(output, "ae_main", ae_manuscript_text, "ae_summary_manuscript.txt")
  })
}
