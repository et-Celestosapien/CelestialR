# ============================================================================
# Module: Oncology Response Assessment (Waterfall, Spider, Swimmer)
# ============================================================================

responseUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Plot Settings", status = "primary",
        solidHeader = TRUE, width = 3,
        tabsetPanel(
          id = ns("plot_tabs"),
          tabPanel("WF", icon = icon("chart-bar"),
            br(),
            uiOutput(ns("wf_id_col_ui")),
            uiOutput(ns("wf_change_ui")),
            uiOutput(ns("wf_response_ui")),
            checkboxInput(ns("wf_recist_lines"), "Show RECIST Lines", TRUE)
          ),
          tabPanel("Spider", icon = icon("chart-line"),
            br(),
            uiOutput(ns("sp_id_col_ui")),
            uiOutput(ns("sp_time_ui")),
            uiOutput(ns("sp_change_ui")),
            uiOutput(ns("sp_color_ui"))
          ),
          tabPanel("Swimmer", icon = icon("swimming-pool"),
            br(),
            uiOutput(ns("sw_id_col_ui")),
            uiOutput(ns("sw_time_ui")),
            uiOutput(ns("sw_status_ui")),
            uiOutput(ns("sw_color_ui"))
          )
        ),
        analysis_controls(ns)
      ),
      column(9,
        conditionalPanel(
          condition = sprintf("input['%s'] == 'WF'", ns("plot_tabs")),
          box(
            title = "Waterfall Plot", status = "primary", width = 12,
            plot_controls(ns, "wf", "Waterfall"),
            withSpinner(plotOutput(ns("waterfall_plot"), height = "500px"),
                        type = 6, color = CELESTIAL_COLORS$primary)
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Spider'", ns("plot_tabs")),
          box(
            title = "Spider Plot", status = "primary", width = 12,
            plot_controls(ns, "sp", "Spider"),
            withSpinner(plotOutput(ns("spider_plot"), height = "500px"),
                        type = 6, color = CELESTIAL_COLORS$primary)
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Swimmer'", ns("plot_tabs")),
          box(
            title = "Swimmer Plot", status = "primary", width = 12,
            plot_controls(ns, "sw", "Swimmer"),
            withSpinner(plotOutput(ns("swimmer_plot"), height = "600px"),
                        type = 6, color = CELESTIAL_COLORS$primary)
          )
        )
      )
    )
  )
}

responseServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    id_col_choices <- reactive({
      req(dataset())
      c(get_factor_cols(dataset()), get_numeric_cols(dataset()))
    })

    output$wf_id_col_ui <- renderUI({
      req(id_col_choices())
      selectInput(ns("wf_id_col"), "Patient ID Column:", choices = id_col_choices())
    })
    output$wf_change_ui <- renderUI({
      req(dataset())
      selectInput(ns("wf_change"), "% Change from Baseline:",
                  choices = get_numeric_cols(dataset()))
    })
    output$wf_response_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("wf_response"), "Response Category (Optional):",
                  choices = c("None", fac_cols))
    })
    output$sp_id_col_ui <- renderUI({
      req(id_col_choices())
      selectInput(ns("sp_id_col"), "Patient ID Column:", choices = id_col_choices())
    })
    output$sp_time_ui <- renderUI({
      req(dataset())
      selectInput(ns("sp_time"), "Time Variable:", choices = get_numeric_cols(dataset()))
    })
    output$sp_change_ui <- renderUI({
      req(dataset())
      selectInput(ns("sp_change"), "% Change Variable:", choices = get_numeric_cols(dataset()))
    })
    output$sp_color_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("sp_color"), "Color By (Optional):", choices = c("None", fac_cols))
    })
    output$sw_id_col_ui <- renderUI({
      req(id_col_choices())
      selectInput(ns("sw_id_col"), "Patient ID Column:", choices = id_col_choices())
    })
    output$sw_time_ui <- renderUI({
      req(dataset())
      selectInput(ns("sw_time"), "Follow-up Time:", choices = get_numeric_cols(dataset()))
    })
    output$sw_status_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("sw_status"), "Status Variable (Optional):", choices = c("None", fac_cols))
    })
    output$sw_color_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("sw_color"), "Color By (Optional):", choices = c("None", fac_cols))
    })

    observeEvent(input$reset_module, {
      shinyjs::reset("plot_tabs")
    })

    wf_plot_obj <- reactive({
      req(dataset(), input$wf_id_col, input$wf_change)
      df <- as.data.frame(dataset())
      id_col <- input$wf_id_col
      validate(need(id_col %in% names(df), "Invalid patient ID column."))

      p <- ggplot(df, aes(x = reorder(.data[[id_col]], -.data[[input$wf_change]]),
                          y = .data[[input$wf_change]]))

      if (!is.null(input$wf_response) && input$wf_response != "None") {
        resp <- as.character(df[[input$wf_response]])
        fill_vals <- recist_colors[resp]
        fill_vals[is.na(fill_vals)] <- CELESTIAL_COLORS$primary
        p <- p + geom_col(aes(fill = .data[[input$wf_response]])) +
          scale_fill_manual(values = recist_colors, na.value = CELESTIAL_COLORS$primary)
      } else {
        p <- p + geom_col(fill = CELESTIAL_COLORS$primary)
      }

      p <- p + labs(title = "Waterfall Plot", y = "% Change", x = "Patient") +
        theme_celestial(current_theme())

      if (isTRUE(input$wf_recist_lines)) {
        p <- p + geom_hline(yintercept = c(20, -30), linetype = "dashed", color = "red")
      }
      p
    }) %>% bindEvent(input$run_analysis)

    output$waterfall_plot <- renderPlot({
      req(wf_plot_obj())
      wf_plot_obj()
    }, bg = "transparent")

    sp_plot_obj <- reactive({
      req(dataset(), input$sp_id_col, input$sp_time, input$sp_change)
      df <- as.data.frame(dataset())
      id_col <- input$sp_id_col
      p <- ggplot(df, aes(x = .data[[input$sp_time]], y = .data[[input$sp_change]],
                          group = .data[[id_col]]))
      if (!is.null(input$sp_color) && input$sp_color != "None") {
        p <- p + geom_line(aes(color = .data[[input$sp_color]]), alpha = 0.7) +
          geom_point(aes(color = .data[[input$sp_color]]))
      } else {
        p <- p + geom_line(color = CELESTIAL_COLORS$primary, alpha = 0.6) +
          geom_point(color = CELESTIAL_COLORS$primary)
      }
      p + labs(title = "Spider Plot", x = "Time", y = "% Change") +
        theme_celestial(current_theme())
    }) %>% bindEvent(input$run_analysis)

    output$spider_plot <- renderPlot({
      req(sp_plot_obj())
      sp_plot_obj()
    }, bg = "transparent")

    sw_plot_obj <- reactive({
      req(dataset(), input$sw_id_col, input$sw_time)
      df <- as.data.frame(dataset())
      id_col <- input$sw_id_col
      p <- ggplot(df, aes(x = reorder(.data[[id_col]], .data[[input$sw_time]]),
                          y = .data[[input$sw_time]]))
      if (!is.null(input$sw_color) && input$sw_color != "None") {
        p <- p + geom_col(aes(fill = .data[[input$sw_color]]), width = 0.7) +
          scale_fill_manual(values = onco_palette)
      } else {
        p <- p + geom_col(fill = CELESTIAL_COLORS$primary, width = 0.7)
      }
      p + coord_flip() +
        labs(title = "Swimmer Plot", x = "Patient", y = "Time on Study") +
        theme_celestial(current_theme())
    }) %>% bindEvent(input$run_analysis)

    output$swimmer_plot <- renderPlot({
      req(sw_plot_obj())
      sw_plot_obj()
    }, bg = "transparent")

    output$dl_plt_wf <- downloadHandler(
      filename = function() "waterfall_plot.png",
      content = function(file) ggsave(file, wf_plot_obj(), width = 10, height = 6)
    )
    output$dl_plt_sp <- downloadHandler(
      filename = function() "spider_plot.png",
      content = function(file) ggsave(file, sp_plot_obj(), width = 10, height = 6)
    )
    output$dl_plt_sw <- downloadHandler(
      filename = function() "swimmer_plot.png",
      content = function(file) ggsave(file, sw_plot_obj(), width = 8, height = 10)
    )
  })
}
