# ============================================================================
# Module: Competing Risks Analysis (Refactored)
# ============================================================================

library(shiny)
library(shinydashboard)
library(survival)
library(gt)

competingRisksUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Competing Risks Settings", status = "primary", solidHeader = TRUE, width = 3,
        uiOutput(ns("time_var_ui")),
        uiOutput(ns("event_var_ui")),
        uiOutput(ns("event_interest_ui")),
        uiOutput(ns("event_competing_ui")),
        hr(),
        uiOutput(ns("group_var_ui")),
        hr(),
        h5("Fine-Gray Model"),
        uiOutput(ns("fg_vars_ui")),
        analysis_controls(ns)
      ),
      column(9,
        box(
          title = "Cumulative Incidence Curves", status = "primary", width = 12,
          plot_controls(ns, "cif_main", "CIF Plot"),
          withSpinner(plotOutput(ns("cif_plot"), height = "500px"), type = 6, color = "#7c3aed"),
          uiOutput(ns("cif_interpretation"))
        ),
        box(
          title = "Gray's Test", status = "success", width = 12,
          table_controls(ns, "gray"),
          div(id = ns("cont_gray"),
            withSpinner(gt_output(ns("gray_test")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Cumulative Incidence at Timepoints", status = "info", width = 6,
          table_controls(ns, "cif_time"),
          div(id = ns("cont_cif_time"),
            withSpinner(gt_output(ns("cif_timepoints")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Event Summary", status = "info", width = 6,
          table_controls(ns, "event_sum"),
          div(id = ns("cont_event_sum"),
            withSpinner(gt_output(ns("event_summary")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Fine-Gray Subdistribution Hazard Model", status = "warning", width = 12,
          collapsible = TRUE, collapsed = FALSE,
          table_controls(ns, "fg_model"),
          div(id = ns("cont_fg_model"),
            withSpinner(gt_output(ns("fg_table")), type = 6, color = "#7c3aed")
          ),
          uiOutput(ns("fg_interpretation"))
        ),
        box(
          title = "Interpretation Guide", status = "info", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          tags$div(style = "padding:10px;",
            tags$h5("Competing Risks vs. Standard KM:"),
            tags$ul(
              tags$li("Standard KM treats competing events as censored, which ", tags$b("overestimates"), " the event of interest."),
              tags$li("Cumulative incidence properly accounts for competing events."),
              tags$li(tags$b("Example:"), " In cancer-specific mortality, death from other causes is a competing event."),
              tags$li("The Fine-Gray model estimates subdistribution hazard ratios (sHR) for the event of interest.")
            )
          )
        ),
        box(
          title = "Manuscript Results", status = "success", width = 12,
          manuscript_panel(ns, "cr_main", "Results text for your manuscript")
        )
      )
    )
  )
}

competingRisksServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$time_var_ui <- renderUI({
      req(dataset())
      selectInput(ns("time_var"), "Time Variable:", choices = names(dataset()))
    })
    output$event_var_ui <- renderUI({
      req(dataset())
      selectInput(ns("event_var"), "Event Status Variable:", choices = names(dataset()))
    })
    output$event_interest_ui <- renderUI({
      req(dataset(), input$event_var)
      vals <- unique(na.omit(dataset()[[input$event_var]]))
      selectInput(ns("event_interest"), "Event of Interest (e.g., Cancer Death):", choices = vals)
    })
    output$event_competing_ui <- renderUI({
      req(dataset(), input$event_var, input$event_interest)
      vals <- setdiff(unique(na.omit(dataset()[[input$event_var]])), input$event_interest)
      selectizeInput(ns("event_competing"), "Competing Event(s) (e.g., Other Death):",
                     choices = vals, multiple = TRUE)
    })
    output$group_var_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("group_var"), "Grouping Variable (Optional):",
                  choices = c("None", fac_cols))
    })
    output$fg_vars_ui <- renderUI({
      req(dataset())
      selectizeInput(ns("fg_vars"), "Covariates for Fine-Gray Model:",
                     choices = names(dataset()), multiple = TRUE)
    })

    # --- Reset Logic ---
    observeEvent(input$reset_module, {
      updateSelectInput(session, "group_var", selected = "None")
      updateSelectizeInput(session, "fg_vars", selected = character(0))
    })

    # --- Prepared data ---
    cr_data <- reactive({
      req(dataset(), input$time_var, input$event_var, input$event_interest)
      df <- as.data.frame(dataset())
      df$time <- suppressWarnings(as.numeric(df[[input$time_var]]))
      ev <- df[[input$event_var]]
      df$event_status <- ifelse(is.na(ev), NA_real_, 0)
      df$event_status[!is.na(ev) & ev == input$event_interest] <- 1
      if (!is.null(input$event_competing)) {
        df$event_status[!is.na(ev) & ev %in% input$event_competing] <- 2
      }
      df[!is.na(df$time) & !is.na(df$event_status), , drop = FALSE]
    }) %>% bindEvent(input$run_analysis)

    # --- Analysis ---
    cum_inc <- reactive({
      req(cr_data())
      require_packages_ui("tidycmprsk")
      df <- cr_data()
      form <- if (input$group_var == "None") {
        Surv(time, as.factor(event_status)) ~ 1
      } else {
        safe_formula("Surv(time, as.factor(event_status))", input$group_var)
      }
      cuminc(form, data = df)
    })

    output$cif_plot <- renderPlot({
      req(cum_inc())
      require_packages_ui(c("tidycmprsk", "ggsurvfit"))
      cum_inc() %>% ggsurvfit::ggcuminc() + labs(title = "Cumulative Incidence") +
        theme_celestial(current_theme())
    })

    output$gray_test <- render_gt({
      req(cum_inc())
      if (input$group_var == "None") {
        validate(need(FALSE, "Select a grouping variable for Gray's test."))
      }
      tryCatch(cum_inc() %>% tidycmprsk::glance() %>% gt(), error = function(e) {
        validate(need(FALSE, paste("Gray's test failed:", e$message)))
      })
    })

    cif_timepoints_df <- reactive({
      req(cr_data())
      require_packages_ui("tidycmprsk")
      df <- cr_data()
      times <- c(12, 24, 36, 60)
      ci <- tryCatch({
        tidycmprsk::cuminc(Surv(time, as.factor(event_status)) ~ 1, data = df)
      }, error = function(e) NULL)
      validate(need(!is.null(ci), "Could not compute cumulative incidence."))
      tryCatch({
        td <- tidycmprsk::tidy(ci, times = times)
        if ("outcome" %in% names(td)) {
          td <- td[as.character(td$outcome) == "1", , drop = FALSE]
        }
        data.frame(
          Time = td$time,
          CIF = round(td$estimate, 3),
          Lower = round(td$conf.low, 3),
          Upper = round(td$conf.high, 3),
          stringsAsFactors = FALSE
        )
      }, error = function(e) {
        data.frame(Time = times, CIF = NA, Lower = NA, Upper = NA)
      })
    })

    output$cif_timepoints <- render_gt({
      req(cif_timepoints_df())
      cif_timepoints_df() %>% gt() %>% tab_header(title = "CIF at Timepoints")
    })

    output$event_summary <- render_gt({
      req(cr_data())
      df <- cr_data()
      tbl <- as.data.frame(table(Event = df$event_status))
      names(tbl)[2] <- "N"
      tbl$Event <- factor(tbl$Event, levels = c(0, 1, 2),
                          labels = c("Censored", "Event of Interest", "Competing"))
      tbl %>% gt() %>% tab_header(title = "Event Summary")
    })

    output$fg_table <- render_gt({
      req(cr_data(), input$fg_vars)
      require_packages_ui("tidycmprsk")
      validate(need(length(input$fg_vars) > 0, "Select covariates for Fine-Gray model."))
      df <- cr_data()
      form <- safe_formula("Surv(time, event_status == 1)", input$fg_vars)
      fit <- tryCatch({
        tidycmprsk::crr(form, data = df)
      }, error = function(e) NULL)
      validate(need(!is.null(fit), "Fine-Gray model could not be fitted."))
      broom::tidy(fit, exponentiate = TRUE) %>% gt()
    })

    output$cif_interpretation <- renderUI({
      req(cr_data())
      interpretation_box(
        "Cumulative incidence curves show the probability of the event of interest, accounting for competing events.",
        type = "info"
      )
    })

    output$fg_interpretation <- renderUI({
      req(input$fg_vars)
      interpretation_box(
        "Fine-Gray subdistribution hazard ratios (sHR) estimate association with the event of interest while treating competing events as censoring for that outcome.",
        type = "info"
      )
    })

    output$dl_tbl_cif_time <- downloadHandler(
      filename = function() "cif_timepoints.csv",
      content = function(file) {
        req(cif_timepoints_df())
        write.csv(cif_timepoints_df(), file, row.names = FALSE)
      }
    )

    output$dl_tbl_event_sum <- downloadHandler(
      filename = function() "event_summary.csv",
      content = function(file) {
        req(cr_data())
        write.csv(as.data.frame(table(cr_data()$event_status)), file)
      }
    )

    output$dl_tbl_fg_model <- downloadHandler(
      filename = function() "fine_gray.csv",
      content = function(file) {
        req(cr_data(), input$fg_vars, pkg_available("tidycmprsk"))
        df <- cr_data()
        form <- safe_formula("Surv(time, event_status == 1)", input$fg_vars)
        fit <- tidycmprsk::crr(form, data = df)
        write.csv(broom::tidy(fit, exponentiate = TRUE), file)
      }
    )

    # --- Export Handlers ---
    output$dl_plt_cif_main <- downloadHandler(
      filename = function() "cif_plot.png",
      content = function(file) {
        req(pkg_available("ggsurvfit"))
        p <- cum_inc() %>% ggsurvfit::ggcuminc() + theme_celestial(current_theme())
        ggsave(file, p, width = 10, height = 8)
      }
    )

    output$dl_tbl_gray <- downloadHandler(
      filename = function() "grays_test.csv",
      content = function(file) write.csv(as.data.frame(tidycmprsk::glance(cum_inc())), file)
    )

    fg_fit <- reactive({
      if (length(input$fg_vars %||% character(0)) == 0) return(NULL)
      req(cr_data(), input$fg_vars, pkg_available("tidycmprsk"))
      df <- cr_data()
      form <- safe_formula("Surv(time, event_status == 1)", input$fg_vars)
      tryCatch(tidycmprsk::crr(form, data = df), error = function(e) NULL)
    })

    cr_manuscript_text <- reactive({
      req(cr_data())
      competing_risks_manuscript(
        cr_data = cr_data(),
        cum_inc = if (input$group_var != "None") cum_inc() else NULL,
        group_var = input$group_var %||% "None",
        event_interest = input$event_interest,
        fg_fit = if (length(input$fg_vars %||% character(0)) > 0) fg_fit() else NULL
      )
    }) %>% bindEvent(input$run_analysis, ignoreNULL = FALSE)

    bind_manuscript_panel(output, "cr_main", cr_manuscript_text, "competing_risks_manuscript.txt")
  })
}
