# ============================================================================
# Module: Descriptive Statistics (Frequencies, Descriptives, Explore)
# ============================================================================

library(shiny)
library(shinydashboard)
library(gt)
library(ggplot2)
library(dplyr)
library(tidyr)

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
            uiOutput(ns("freq_vars_ui")),
            checkboxInput(ns("freq_show_table"), "Show Tables", TRUE),
            checkboxInput(ns("freq_show_chart"), "Show Bar Charts", TRUE),
            checkboxInput(ns("freq_show_pie"), "Show Pie Charts", FALSE)
          ),
          tabPanel("Desc", icon = icon("calculator"),
            br(),
            uiOutput(ns("desc_vars_ui")),
            uiOutput(ns("desc_group_ui")),
            checkboxInput(ns("desc_show_skew"), "Include Skewness", TRUE)
          ),
          tabPanel("Explore", icon = icon("search"),
            br(),
            uiOutput(ns("explore_vars_ui")),
            uiOutput(ns("explore_group_ui")),
            checkboxInput(ns("explore_qq"), "Show Q-Q Plots", TRUE),
            checkboxInput(ns("explore_box"), "Show Box Plots", TRUE),
            checkboxInput(ns("explore_normality"), "Run Normality Tests", TRUE)
          )
        ),
        analysis_controls(ns)
      ),
      column(9,
        # Frequencies Output
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Freq'", ns("desc_tabs")),
          uiOutput(ns("freq_results_ui"))
        ),
        # Descriptives Output
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Desc'", ns("desc_tabs")),
          box(
            title = "Descriptive Statistics", status = "primary", width = 12,
            table_controls(ns, "desc_main"),
            div(id = ns("cont_desc_main"),
              withSpinner(gt_output(ns("desc_table")),
                          type = 6, color = "#7c3aed")
            ),
            uiOutput(ns("desc_interpretation"))
          )
        ),
        # Explore Output
        conditionalPanel(
          condition = sprintf("input['%s'] == 'Explore'", ns("desc_tabs")),
          uiOutput(ns("explore_results_ui"))
        )
      )
    )
  )
}

descriptiveServer <- function(id, dataset, current_theme) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # --- Dynamic UI Selectors ---
    output$freq_vars_ui <- renderUI({
      req(dataset())
      selectizeInput(ns("freq_vars"), "Variables to Analyze:",
                     choices = names(dataset()), multiple = TRUE)
    })

    output$desc_vars_ui <- renderUI({
      req(dataset())
      num_cols <- get_numeric_cols(dataset())
      selectizeInput(ns("desc_vars"), "Numeric Variables:",
                     choices = num_cols, multiple = TRUE)
    })

    output$desc_group_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("desc_group"), "Group By (optional):",
                  choices = c("None", fac_cols))
    })

    output$explore_vars_ui <- renderUI({
      req(dataset())
      num_cols <- get_numeric_cols(dataset())
      selectizeInput(ns("explore_vars"), "Variables to Explore:",
                     choices = num_cols, multiple = TRUE)
    })

    output$explore_group_ui <- renderUI({
      req(dataset())
      fac_cols <- get_factor_cols(dataset())
      selectInput(ns("explore_group"), "Group By (optional):",
                  choices = c("None", fac_cols))
    })

    # --- Reset Logic ---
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
      df <- dataset()
      results <- list()
      for (v in input$freq_vars) {
        vals <- df[[v]]
        tbl <- as.data.frame(table(vals, useNA = "ifany"))
        names(tbl) <- c("Value", "Frequency")
        tbl$Percent <- round(tbl$Frequency / sum(tbl$Frequency) * 100, 1)
        valid_sum <- sum(tbl$Frequency[!is.na(tbl$Value)])
        tbl$Valid_Percent <- round(tbl$Frequency / valid_sum * 100, 1)
        tbl$Cumulative_Percent <- cumsum(tbl$Valid_Percent)
        results[[v]] <- tbl
      }
      results
    }) %>% bindEvent(input$run_analysis)

    output$freq_results_ui <- renderUI({
      req(freq_analysis())
      vars <- names(freq_analysis())
      tagList(
        lapply(vars, function(v) {
          box(
            title = paste("Frequency:", v), status = "primary", width = 12,
            collapsible = TRUE,
            # Table Section
            if (isTRUE(input$freq_show_table)) {
              tagList(
                table_controls(ns, paste0("freq_", make.names(v))),
                div(id = ns(paste0("cont_freq_", make.names(v))),
                  gt_output(ns(paste0("tbl_freq_", make.names(v))))
                ),
                hr()
              )
            },
            # Charts Section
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
      for (v in names(res)) {
        local({
          var_name <- v
          df_freq <- res[[var_name]]
          # Table
          output[[paste0("tbl_freq_", make.names(var_name))]] <- render_gt({
            df_freq %>% gt() %>% 
              tab_header(title = paste("Frequencies:", var_name)) %>%
              tab_options(table.width = pct(100))
          })
          # Bar Chart
          output[[paste0("bar_freq_", make.names(var_name))]] <- renderPlot({
            df_plot <- df_freq
            df_plot$Value <- factor(df_plot$Value, levels = df_plot$Value)
            ggplot(df_plot, aes(x = Value, y = Frequency)) +
              geom_col(fill = ONCODASH_COLORS$primary, alpha = 0.85) +
              labs(title = paste("Distribution:", var_name), x = "Category", y = "Count") + 
              theme_oncodash(current_theme())
          }, bg = "transparent")
          # Pie Chart
          output[[paste0("pie_freq_", make.names(var_name))]] <- renderPlot({
            ggplot(df_freq, aes(x = "", y = Frequency, fill = Value)) +
              geom_col(width = 1, color = "white", linewidth = 0.5) + 
              coord_polar(theta = "y") +
              theme_void() +
              theme(
                legend.position = "right",
                legend.text = element_text(color = if(current_theme()=="dark") "#f1f5f9" else "#0f172a"),
                plot.background = element_rect(fill = "transparent", color = NA)
              )
          }, bg = "transparent")
          # Download Table
          output[[paste0("dl_tbl_freq_", make.names(var_name))]] <- downloadHandler(
            filename = function() paste0("freq_table_", var_name, ".csv"),
            content = function(file) write.csv(df_freq, file, row.names = FALSE)
          )
          # Download Bar
          output[[paste0("dl_plt_bar_", make.names(var_name))]] <- downloadHandler(
            filename = function() paste0("freq_bar_", var_name, ".png"),
            content = function(file) {
              p <- ggplot(df_freq, aes(x = Value, y = Frequency)) +
                geom_col(fill = "#7c3aed") + labs(title = var_name) +
                theme_oncodash(current_theme())
              ggsave(file, p, width = 8, height = 6)
            }
          )
        })
      }
    })

    # ===================== DESCRIPTIVES =====================
    desc_results <- reactive({
      req(dataset(), input$desc_vars)
      df <- dataset()
      vars <- input$desc_vars
      calc_stats <- function(x) {
        x <- na.omit(as.numeric(x))
        if (length(x) == 0) return(NULL)
        data.frame(N = length(x), Mean = round(mean(x), 2), SD = round(sd(x), 2),
                   Median = round(median(x), 2), Min = min(x), Max = max(x))
      }
      do.call(rbind, lapply(vars, function(v) {
        x <- na.omit(as.numeric(df[[v]]))
        if (length(x) == 0) return(NULL)
        
        stats <- data.frame(
          Variable = v,
          N = length(x),
          Mean = round(mean(x), 2),
          SD = round(sd(x), 2),
          Median = round(median(x), 2),
          Min = min(x),
          Max = max(x)
        )
        
        if (isTRUE(input$desc_show_skew)) {
          stats$Skewness <- round(moments::skewness(x), 3)
          stats$Kurtosis <- round(moments::kurtosis(x), 3)
        }
        stats
      }))
    }) %>% bindEvent(input$run_analysis)

    output$desc_table <- render_gt({
      req(desc_results())
      desc_results() %>% 
        gt() %>% 
        tab_header(title = "Descriptive Statistics Summary") %>%
        tab_options(table.width = pct(100))
    })

    output$desc_interpretation <- renderUI({
      req(desc_results())
      if (!isTRUE(input$desc_show_skew)) return(NULL)
      
      res <- desc_results()
      interpretations <- lapply(1:nrow(res), function(i) {
        v <- res$Variable[i]
        sk <- res$Skewness[i]
        msg <- if (abs(sk) < 0.5) "fairly symmetrical" else if (abs(sk) < 1) "moderately skewed" else "highly skewed"
        direction <- if (sk > 0) "positively" else "negatively"
        
        tags$p(tags$b(v, ":"), sprintf(" The distribution is %s (%s, skew = %s).", 
                                       msg, direction, sk))
      })
      
      tagList(
        hr(),
        tags$h4("Skewness Interpretation"),
        interpretations
      )
    })

    output$dl_tbl_desc_main <- downloadHandler(
      filename = function() "descriptive_statistics.csv",
      content = function(file) write.csv(desc_results(), file, row.names = FALSE)
    )

    # ===================== EXPLORE =====================
    explore_analysis <- reactive({
      req(dataset(), input$explore_vars)
      df <- dataset()
      vars <- input$explore_vars
      results <- list()
      for (v in vars) {
        x <- na.omit(as.numeric(df[[v]]))
        results[[v]] <- list(data = x, normality = if (isTRUE(input$explore_normality)) shapiro.test(x) else NULL)
      }
      results
    }) %>% bindEvent(input$run_analysis)

    output$explore_results_ui <- renderUI({
      req(explore_analysis())
      vars <- names(explore_analysis())
      tagList(lapply(vars, function(v) {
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
              if (isTRUE(input$explore_box)) {
                tagList(
                  plotOutput(ns(paste0("box_explore_", make.names(v))), height = "200px"),
                  plot_controls(ns, paste0("box_", make.names(v)), "Box Plot")
                )
              }
            )
          ),
          if (isTRUE(input$explore_normality)) {
            tagList(
              hr(),
              table_controls(ns, paste0("norm_", make.names(v))),
              div(id = ns(paste0("cont_norm_", make.names(v))),
                gt_output(ns(paste0("tbl_norm_", make.names(v))))
              ),
              uiOutput(ns(paste0("norm_interpret_", make.names(v))))
            )
          }
        )
      }))
    })

    observe({
      req(explore_analysis())
      res <- explore_analysis()
      for (v in names(res)) {
        local({
          var_name <- v
          dat <- res[[var_name]]
          # Histogram
          output[[paste0("hist_explore_", make.names(var_name))]] <- renderPlot({
            ggplot(data.frame(x = dat$data), aes(x = x)) +
              geom_histogram(fill = ONCODASH_COLORS$primary, color = "white", bins = 30) +
              labs(title = paste("Histogram:", var_name), x = var_name, y = "Count") +
              theme_oncodash(current_theme())
          }, bg = "transparent")

          # Q-Q Plot
          output[[paste0("qq_explore_", make.names(var_name))]] <- renderPlot({
            req(input$explore_qq)
            ggplot(data.frame(x = dat$data), aes(sample = x)) +
              stat_qq(color = ONCODASH_COLORS$primary) + 
              stat_qq_line(color = ONCODASH_COLORS$danger) +
              labs(title = paste("Q-Q Plot:", var_name)) +
              theme_oncodash(current_theme())
          }, bg = "transparent")
          
          # Box Plot
          output[[paste0("box_explore_", make.names(var_name))]] <- renderPlot({
            req(input$explore_box)
            ggplot(data.frame(x = dat$data, y = 1), aes(x = x, y = y)) +
              geom_boxplot(fill = ONCODASH_COLORS$primary, alpha = 0.5, color = ONCODASH_COLORS$primary) +
              labs(title = paste("Box Plot:", var_name), x = var_name, y = "") +
              theme_oncodash(current_theme()) +
              theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
          }, bg = "transparent")

          # Normality Table
          output[[paste0("tbl_norm_", make.names(var_name))]] <- render_gt({
            req(dat$normality)
            sw <- dat$normality
            data.frame(Statistic = "Shapiro-Wilk W", Value = round(sw$statistic, 4),
                       P = format_pval(sw$p.value)) %>% 
              gt() %>%
              tab_options(table.width = pct(100))
          })

          # Normality Interpretation
          output[[paste0("norm_interpret_", make.names(var_name))]] <- renderUI({
            req(dat$normality)
            p_val <- dat$normality$p.value
            is_normal <- p_val > 0.05
            msg <- if(is_normal) {
              "The p-value is > 0.05, suggesting the data follows a normal distribution."
            } else {
              "The p-value is <= 0.05, suggesting a significant deviation from normality."
            }
            tags$div(style = "margin-top: 10px;",
              tags$span(class = if(is_normal) "text-success" else "text-danger", 
                        tags$b("Interpretation: "), msg)
            )
          })

          # Download Hist
          output[[paste0("dl_plt_hist_", make.names(var_name))]] <- downloadHandler(
            filename = function() paste0("hist_", var_name, ".png"),
            content = function(file) {
              p <- ggplot(data.frame(x = dat$data), aes(x = x)) +
                geom_histogram(fill = ONCODASH_COLORS$primary, color = "white") + 
                labs(title = var_name) + theme_oncodash(current_theme())
              ggsave(file, p, width = 8, height = 6)
            }
          )
          
          # Download Q-Q
          output[[paste0("dl_plt_qq_", make.names(var_name))]] <- downloadHandler(
            filename = function() paste0("qq_", var_name, ".png"),
            content = function(file) {
              p <- ggplot(data.frame(x = dat$data), aes(sample = x)) +
                stat_qq() + stat_qq_line() + labs(title = var_name) + theme_oncodash(current_theme())
              ggsave(file, p, width = 8, height = 6)
            }
          )

          # Download Box
          output[[paste0("dl_plt_box_", make.names(var_name))]] <- downloadHandler(
            filename = function() paste0("box_", var_name, ".png"),
            content = function(file) {
              p <- ggplot(data.frame(x = dat$data, y = 1), aes(x = x, y = y)) +
                geom_boxplot(fill = ONCODASH_COLORS$primary) + labs(title = var_name) + theme_oncodash(current_theme())
              ggsave(file, p, width = 8, height = 6)
            }
          )
        })
      }
    })
  })
}
