# ============================================================================
# Module: Prognostic Nomogram Builder
# ============================================================================

nomogramUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Nomogram Settings", status = "primary", solidHeader = TRUE, width = 3,
        radioButtons(ns("model_type"), "Outcome Type:",
                     choices = c("Survival (Cox)" = "Cox", "Binary (Logistic)" = "Logistic"),
                     selected = "Cox"),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Cox'", ns("model_type")),
          survivalVarsUI(ns)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Logistic'", ns("model_type")),
          uiOutput(ns("outcome_ui")),
          uiOutput(ns("outcome_event_ui"))
        ),
        hr(),
        uiOutput(ns("covariates_ui")),
        uiOutput(ns("ref_levels_ui")),
        analysis_controls(ns)
      ),
      column(9,
        box(
          title = "Model Summary", status = "primary", width = 12,
          table_controls(ns, "nomo_model"),
          div(id = ns("cont_nomo_model"),
            withSpinner(gt_output(ns("model_table")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Nomogram", status = "success", width = 12,
          plot_controls(ns, "nomogram", "Nomogram"),
          withSpinner(plotOutput(ns("nomogram_plot"), height = "550px"), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Manuscript Results", status = "success", width = 12,
          manuscript_panel(ns, "nomo_main", "Results text for your manuscript")
        )
      )
    )
  )
}

nomogramServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    register_survival_vars(input, output, session, dataset)

    output$outcome_ui <- renderUI({
      req(dataset())
      selectInput(ns("outcome_var"), "Outcome Variable (Binary):", choices = get_factor_cols(dataset()))
    })
    output$outcome_event_ui <- renderUI({
      req(dataset(), input$outcome_var)
      vals <- unique(na.omit(dataset()[[input$outcome_var]]))
      selectInput(ns("outcome_event"), "Event Value:", choices = vals)
    })
    output$covariates_ui <- renderUI({
      req(dataset())
      selectizeInput(ns("covariates"), "Predictor Variables:", choices = names(dataset()), multiple = TRUE)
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

    # Prepared data + formula, shared by the summary-table fit and the
    # rms-based nomogram fit below (avoids fitting the model logic twice)
    nomo_prep <- reactive({
      req(dataset(), input$covariates)
      df <- as.data.frame(dataset())

      if (identical(input$model_type, "Cox")) {
        req(input$time_var, input$event_var, input$event_target)
        df$time <- as.numeric(df[[input$time_var]])
        df$event <- ifelse(df[[input$event_var]] == input$event_target, 1, 0)
        df <- apply_releveling(df, input$covariates, input)
        df_sub <- df %>% select(time, event, all_of(input$covariates)) %>% na.omit()
        form <- safe_formula("Surv(time, event)", input$covariates)
      } else {
        req(input$outcome_var, input$outcome_event)
        df$outcome <- ifelse(df[[input$outcome_var]] == input$outcome_event, 1, 0)
        df <- apply_releveling(df, input$covariates, input)
        df_sub <- df %>% select(outcome, all_of(input$covariates)) %>% na.omit()
        form <- safe_formula("outcome", input$covariates)
      }
      list(df_sub = df_sub, form = form, model_type = input$model_type)
    }) %>% bindEvent(input$run_analysis)

    nomo_fit <- reactive({
      req(nomo_prep())
      p <- nomo_prep()
      if (identical(p$model_type, "Cox")) {
        tryCatch(coxph(p$form, data = p$df_sub), error = function(e) {
          showNotification(paste("Cox model failed:", e$message), type = "error")
          NULL
        })
      } else {
        tryCatch(glm(p$form, data = p$df_sub, family = binomial), error = function(e) {
          showNotification(paste("Logistic model failed:", e$message), type = "error")
          NULL
        })
      }
    })

    nomo_rms <- reactive({
      req(nomo_prep())
      require_packages_ui("rms")
      p <- nomo_prep()
      tryCatch(
        build_nomogram(p$df_sub, p$form, model_type = p$model_type),
        error = function(e) {
          showNotification(paste("Nomogram could not be built:", e$message), type = "error")
          NULL
        }
      )
    })

    output$model_table <- render_gt({
      req(nomo_fit())
      require_packages_ui(c("gtsummary", "broom.helpers"))
      tbl_regression(nomo_fit(), exponentiate = TRUE) %>% bold_p() %>% as_gt()
    })

    output$nomogram_plot <- renderPlot({
      req(nomo_rms())
      plot(nomo_rms()$nomogram)
    })

    output$dl_tbl_nomo_model <- downloadHandler(
      filename = function() "nomogram_model.csv",
      content = function(file) {
        req(nomo_fit())
        write.csv(broom::tidy(nomo_fit(), exponentiate = TRUE, conf.int = TRUE), file, row.names = FALSE)
      }
    )

    output$dl_plt_nomogram <- downloadHandler(
      filename = function() "nomogram.png",
      content = function(file) {
        req(nomo_rms())
        png(file, width = 1100, height = 750, res = 130)
        plot(nomo_rms()$nomogram)
        dev.off()
      }
    )

    nomo_manuscript_text <- reactive({
      req(nomo_fit())
      nomogram_manuscript(nomo_fit(), model_type = input$model_type)
    }) %>% bindEvent(input$run_analysis, ignoreNULL = FALSE)

    bind_manuscript_panel(output, "nomo_main", nomo_manuscript_text, "nomogram_manuscript.txt")
  })
}
