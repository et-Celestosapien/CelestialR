# ============================================================================
# Module: Sample Size / Power Calculator
# ============================================================================

powerUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Two-Sample Means (t-test)", status = "primary", solidHeader = TRUE, width = 4,
        numericInput(ns("mean1"), "Group 1 Mean:", value = 10, step = 0.1),
        numericInput(ns("mean2"), "Group 2 Mean:", value = 12, step = 0.1),
        numericInput(ns("pooled_sd"), "Pooled SD:", value = 4, min = 0.001, step = 0.1),
        numericInput(ns("means_alpha"), "Alpha (two-sided):", value = 0.05, min = 0.001, max = 0.5, step = 0.01),
        numericInput(ns("means_power"), "Target Power:", value = 0.8, min = 0.5, max = 0.99, step = 0.01),
        actionButton(ns("calc_means"), "Calculate", class = "btn-success btn-block", icon = icon("calculator")),
        hr(),
        uiOutput(ns("means_result"))
      ),
      box(
        title = "Two-Sample Proportions", status = "info", solidHeader = TRUE, width = 4,
        numericInput(ns("p1"), "Proportion 1 (event rate):", value = 0.3, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("p2"), "Proportion 2 (event rate):", value = 0.5, min = 0.001, max = 0.999, step = 0.01),
        numericInput(ns("prop_alpha"), "Alpha (two-sided):", value = 0.05, min = 0.001, max = 0.5, step = 0.01),
        numericInput(ns("prop_power"), "Target Power:", value = 0.8, min = 0.5, max = 0.99, step = 0.01),
        actionButton(ns("calc_prop"), "Calculate", class = "btn-success btn-block", icon = icon("calculator")),
        hr(),
        uiOutput(ns("prop_result"))
      ),
      box(
        title = "Survival (Log-Rank Test)", status = "warning", solidHeader = TRUE, width = 4,
        numericInput(ns("hr"), "Anticipated Hazard Ratio:", value = 0.65, min = 0.001, step = 0.01),
        numericInput(ns("surv_alpha"), "Alpha (two-sided):", value = 0.05, min = 0.001, max = 0.5, step = 0.01),
        numericInput(ns("surv_power"), "Target Power:", value = 0.8, min = 0.5, max = 0.99, step = 0.01),
        numericInput(ns("event_prob"), "Expected Event Probability (by study end):", value = 0.6, min = 0.01, max = 1, step = 0.01),
        actionButton(ns("calc_surv"), "Calculate", class = "btn-success btn-block", icon = icon("calculator")),
        hr(),
        uiOutput(ns("surv_result"))
      )
    ),
    fluidRow(
      box(
        title = "Notes", status = "info", width = 12, collapsible = TRUE, collapsed = TRUE,
        tags$div(style = "padding:10px;",
          tags$ul(
            tags$li("Means/proportions calculations use Cohen's conventions via the ", tags$b("pwr"), " package."),
            tags$li("Survival sample size uses Freedman's (1982) formula for the log-rank test, assuming 1:1 allocation."),
            tags$li("Total N for survival = required events ÷ expected event probability.")
          )
        )
      )
    )
  )
}

powerServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    means_calc <- eventReactive(input$calc_means, {
      require_packages_ui("pwr")
      d <- abs(input$mean1 - input$mean2) / input$pooled_sd
      tryCatch(
        pwr::pwr.t.test(d = d, sig.level = input$means_alpha, power = input$means_power, type = "two.sample"),
        error = function(e) NULL
      )
    })

    output$means_result <- renderUI({
      req(means_calc())
      res <- means_calc()
      interpretation_box(
        paste0("Required sample size: ", ceiling(res$n), " per group (", 2 * ceiling(res$n),
               " total). Effect size d = ", round(res$d, 3), "."),
        type = "success"
      )
    })

    prop_calc <- eventReactive(input$calc_prop, {
      require_packages_ui("pwr")
      h <- pwr::ES.h(input$p1, input$p2)
      tryCatch(
        pwr::pwr.2p.test(h = h, sig.level = input$prop_alpha, power = input$prop_power),
        error = function(e) NULL
      )
    })

    output$prop_result <- renderUI({
      req(prop_calc())
      res <- prop_calc()
      interpretation_box(
        paste0("Required sample size: ", ceiling(res$n), " per group (", 2 * ceiling(res$n),
               " total). Effect size h = ", round(res$h, 3), "."),
        type = "success"
      )
    })

    surv_calc <- eventReactive(input$calc_surv, {
      events <- freedman_events(hr = input$hr, alpha = input$surv_alpha, power = input$surv_power)
      list(events = events, n_total = if (!is.na(events)) events / input$event_prob else NA_real_)
    })

    output$surv_result <- renderUI({
      req(surv_calc())
      res <- surv_calc()
      if (is.na(res$events)) {
        return(interpretation_box("Hazard ratio must be different from 1.", type = "warning"))
      }
      interpretation_box(
        paste0("Required events: ", ceiling(res$events), ". Required total sample size: ",
               ceiling(res$n_total), " (assuming ", round(100 * input$event_prob, 1), "% event probability)."),
        type = "success"
      )
    })
  })
}
