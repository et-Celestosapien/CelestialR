# ============================================================================
# Module: Data Transform (Recode, Compute, Bin, Label)
# ============================================================================

library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(ggplot2)

dataTransformUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Transform Operations", status = "primary",
        solidHeader = TRUE, width = 12,
        tabsetPanel(
          id = ns("transform_tabs"),

          # --- Recode Tab ---
          tabPanel("Recode Variable", icon = icon("exchange-alt"),
            br(),
            fluidRow(
              column(4,
                uiOutput(ns("recode_var_ui")),
                textInput(ns("recode_new_name"),
                          "New Variable Name (leave blank to overwrite):",
                          value = ""),
                helpText("Define mappings as: old1=new1; old2=new2; else=other")
              ),
              column(4,
                uiOutput(ns("recode_current_values")),
                textAreaInput(ns("recode_map"), "Recode Mapping:",
                              value = "", rows = 5,
                              placeholder = paste("e.g.,\n1=Low; 2=Medium;",
                                                 "3=High; else=Unknown"))
              ),
              column(4,
                br(), br(),
                actionButton(ns("apply_recode"), "Apply Recode",
                             class = "btn-primary", icon = icon("check")),
                hr(),
                verbatimTextOutput(ns("recode_preview"))
              )
            )
          ),

          # --- Compute Tab ---
          tabPanel("Compute Variable", icon = icon("calculator"),
            br(),
            fluidRow(
              column(5,
                textInput(ns("compute_name"), "New Variable Name:", value = ""),
                textAreaInput(ns("compute_expr"), "Expression:",
                              value = "", rows = 4,
                              placeholder = paste("e.g., log(tumor_size)\nsqrt(age)\n",
                                                 "ifelse(status == 1, 'Alive', 'Dead')\n",
                                                 "var1 / (var2 + 1)")),
                helpText(paste("Use R syntax. Example: log(variable) for natural log,",
                               "log10(variable) for base 10.")),
                actionButton(ns("apply_compute"), "Compute",
                             class = "btn-primary", icon = icon("check"))
              ),
              column(7,
                h5("Available Variables"),
                verbatimTextOutput(ns("compute_varlist")),
                h5("Preview"),
                verbatimTextOutput(ns("compute_preview"))
              )
            )
          ),

          # --- Bin Tab ---
          tabPanel("Bin Variable", icon = icon("layer-group"),
            br(),
            fluidRow(
              column(4,
                uiOutput(ns("bin_var_ui")),
                textInput(ns("bin_new_name"), "New Variable Name:", value = ""),
                selectInput(ns("bin_method"), "Binning Method:",
                            choices = c("Equal Width" = "equal_width",
                                        "Quantiles" = "quantiles",
                                        "Custom Cut Points" = "custom")),
                conditionalPanel(
                  condition = sprintf("input['%s'] != 'custom'", ns("bin_method")),
                  numericInput(ns("bin_n"), "Number of Bins:",
                               value = 3, min = 2, max = 20)
                ),
                conditionalPanel(
                  condition = sprintf("input['%s'] == 'custom'", ns("bin_method")),
                  textInput(ns("bin_cuts"), "Cut Points (comma-separated):",
                            placeholder = "e.g., 0, 30, 60, 100")
                ),
                textInput(ns("bin_labels"),
                          "Labels (comma-separated, optional):",
                          placeholder = "e.g., Low, Medium, High"),
                actionButton(ns("apply_bin"), "Apply Binning",
                             class = "btn-primary", icon = icon("check"))
              ),
              column(8,
                h5("Variable Distribution"),
                withSpinner(plotOutput(ns("bin_hist"), height = "300px"),
                            type = 6, color = "#7c3aed"),
                verbatimTextOutput(ns("bin_preview"))
              )
            )
          ),

          # --- Time-to-Event Tab ---
          tabPanel("Create Time-to-Event", icon = icon("clock"),
            br(),
            fluidRow(
              column(4,
                uiOutput(ns("tte_start_ui")),
                uiOutput(ns("tte_end_ui")),
                selectInput(ns("tte_unit"), "Time Unit:",
                            choices = c("Days" = "days",
                                        "Months" = "months",
                                        "Years" = "years")),
                textInput(ns("tte_name"), "New Variable Name:",
                          value = "time_to_event"),
                actionButton(ns("apply_tte"), "Create Variable",
                             class = "btn-primary", icon = icon("check"))
              ),
              column(8,
                h5("Preview"),
                verbatimTextOutput(ns("tte_preview"))
              )
            )
          ),

          # --- Z-Score Tab ---
          tabPanel("Standardize", icon = icon("chart-bar"),
            br(),
            fluidRow(
              column(4,
                uiOutput(ns("zscore_var_ui")),
                actionButton(ns("apply_zscore"), "Create Z-Scores",
                             class = "btn-primary", icon = icon("check")),
                helpText("Creates a new variable: z_[varname]")
              ),
              column(8,
                verbatimTextOutput(ns("zscore_preview"))
              )
            )
          )
        )
      )
    ),
    fluidRow(
      box(
        title = "Transformation Log", status = "info", width = 12,
        collapsible = TRUE, collapsed = TRUE,
        verbatimTextOutput(ns("transform_log"))
      )
    )
  )
}

dataTransformServer <- function(id, dataset) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Internal reactive dataset that tracks all transformations
    transformed_data <- reactiveVal(NULL)
    transform_log <- reactiveVal(character(0))

    # Initialize transformed_data when dataset changes (upload)
    observe({
      req(dataset())
      transformed_data(dataset())
    })

    log_action <- function(msg) {
      transform_log(c(transform_log(),
                      paste0("[", format(Sys.time(), "%H:%M:%S"), "] ", msg)))
    }

    # --- Dynamic UI ---
    output$recode_var_ui <- renderUI({
      req(transformed_data())
      selectInput(ns("recode_var"), "Variable to Recode:",
                  choices = names(transformed_data()))
    })

    output$recode_current_values <- renderUI({
      req(transformed_data(), input$recode_var)
      vals <- unique(transformed_data()[[input$recode_var]])
      tags$div(
        h5("Current Values:"),
        tags$code(paste(head(sort(vals), 20), collapse = ", "),
                  if (length(vals) > 20) "..." else "")
      )
    })

    output$bin_var_ui <- renderUI({
      req(transformed_data())
      num_cols <- get_numeric_cols(transformed_data())
      selectInput(ns("bin_var"), "Numeric Variable:", choices = num_cols)
    })

    output$tte_start_ui <- renderUI({
      req(transformed_data())
      selectInput(ns("tte_start"), "Start Date Variable:",
                  choices = names(transformed_data()))
    })

    output$tte_end_ui <- renderUI({
      req(transformed_data())
      selectInput(ns("tte_end"), "End Date Variable:",
                  choices = names(transformed_data()))
    })

    output$zscore_var_ui <- renderUI({
      req(transformed_data())
      num_cols <- get_numeric_cols(transformed_data())
      selectizeInput(ns("zscore_vars"), "Variables to Standardize:",
                     choices = num_cols, multiple = TRUE)
    })

    output$compute_varlist <- renderPrint({
      req(transformed_data())
      cat(paste(names(transformed_data()), collapse = "  |  "))
    })

    # --- Recode ---
    output$recode_preview <- renderPrint({
      req(transformed_data(), input$recode_var, input$recode_map)
      if (nchar(trimws(input$recode_map)) == 0) {
        cat("Enter mappings above.")
        return()
      }
      cat("Mapping preview for '", input$recode_var, "':\n")
      pairs <- trimws(unlist(strsplit(input$recode_map, ";")))
      for (p in pairs) {
        cat("  ", p, "\n")
      }
    })

    observeEvent(input$apply_recode, {
      req(transformed_data(), input$recode_var,
          nchar(trimws(input$recode_map)) > 0)
      tryCatch({
        df <- transformed_data()
        var <- input$recode_var
        new_name <- if (nchar(trimws(input$recode_new_name)) > 0) {
          input$recode_new_name
        } else {
          var
        }

        pairs <- trimws(unlist(strsplit(input$recode_map, ";")))
        old_vals <- df[[var]]
        new_vals <- as.character(old_vals)
        else_val <- NULL

        for (p in pairs) {
          kv <- trimws(unlist(strsplit(p, "=")))
          if (length(kv) == 2) {
            if (tolower(kv[1]) == "else") {
              else_val <- kv[2]
            } else {
              new_vals[as.character(old_vals) == kv[1]] <- kv[2]
            }
          }
        }
        if (!is.null(else_val)) {
          matched <- sapply(pairs, function(p) {
            kv <- trimws(unlist(strsplit(p, "=")))
            if (tolower(kv[1]) != "else") kv[1] else NA
          })
          matched <- na.omit(matched)
          new_vals[!(as.character(old_vals) %in% matched)] <- else_val
        }

        df[[new_name]] <- new_vals
        transformed_data(df)
        showNotification(paste0("Recoded '", var, "' -> '", new_name, "'"),
                         type = "message")
        log_action(paste0("Recode: ", var, " -> ", new_name))
      }, error = function(e) {
        showNotification(paste("Recode error:", e$message), type = "error")
      })
    })

    # --- Compute ---
    output$compute_preview <- renderPrint({
      req(transformed_data(), input$compute_expr)
      tryCatch({
        df <- transformed_data()
        res <- eval(parse(text = input$compute_expr), envir = df)
        cat("Result Preview (first 10):\n")
        print(head(res, 10))
      }, error = function(e) cat("Error in expression:", e$message))
    })

    observeEvent(input$apply_compute, {
      req(transformed_data(), input$compute_name, input$compute_expr)
      tryCatch({
        df <- transformed_data()
        res <- eval(parse(text = input$compute_expr), envir = df)
        df[[input$compute_name]] <- res
        transformed_data(df)
        showNotification(paste0("Computed variable '", input$compute_name, "'"),
                         type = "message")
        log_action(paste0("Compute: ", input$compute_name, " = ",
                          input$compute_expr))
      }, error = function(e) {
        showNotification(paste("Compute error:", e$message), type = "error")
      })
    })

    # --- Bin Histogram ---
    output$bin_hist <- renderPlot({
      req(transformed_data(), input$bin_var)
      df <- transformed_data()
      vals <- na.omit(as.numeric(df[[input$bin_var]]))
      if (length(vals) < 2) {
        plot.new()
        text(0.5, 0.5, "Not enough data")
        return()
      }

      ggplot(data.frame(x = vals), aes(x = x)) +
        geom_histogram(fill = "#7c3aed", color = "white",
                       bins = 30, alpha = 0.85) +
        labs(title = paste("Distribution of", input$bin_var),
             x = input$bin_var, y = "Count") +
        theme_oncodash()
    })

    observeEvent(input$apply_bin, {
      req(transformed_data(), input$bin_var, input$bin_new_name)
      tryCatch({
        df <- transformed_data()
        x <- as.numeric(df[[input$bin_var]])
        new_name <- input$bin_new_name

        if (input$bin_method == "equal_width") {
          df[[new_name]] <- cut(x, breaks = input$bin_n)
        } else if (input$bin_method == "quantiles") {
          breaks <- unique(quantile(x, probs = seq(0, 1,
                                                 length.out = input$bin_n + 1),
                                   na.rm = TRUE))
          df[[new_name]] <- cut(x, breaks = breaks, include.lowest = TRUE)
        } else if (input$bin_method == "custom") {
          cuts <- as.numeric(unlist(strsplit(input$bin_cuts, ",")))
          df[[new_name]] <- cut(x, breaks = cuts)
        }

        if (!is.null(input$bin_labels) && nchar(input$bin_labels) > 0) {
          labs <- trimws(unlist(strsplit(input$bin_labels, ",")))
          levels(df[[new_name]]) <- labs
        }

        transformed_data(df)
        showNotification(paste0("Binned '", input$bin_var, "' into '",
                                new_name, "'"), type = "message")
        log_action(paste0("Bin: ", input$bin_var, " -> ", new_name,
                          " (", input$bin_method, ")"))
      }, error = function(e) {
        showNotification(paste("Binning error:", e$message), type = "error")
      })
    })

    # --- Time-to-Event ---
    observeEvent(input$apply_tte, {
      req(transformed_data(), input$tte_start, input$tte_end, input$tte_name)
      tryCatch({
        df <- transformed_data()
        d1 <- as.Date(df[[input$tte_start]])
        d2 <- as.Date(df[[input$tte_end]])

        diff_days <- as.numeric(difftime(d2, d1, units = "days"))

        df[[input$tte_name]] <- switch(input$tte_unit,
          "days" = diff_days,
          "months" = diff_days / 30.44,
          "years" = diff_days / 365.25
        )

        transformed_data(df)
        showNotification(paste0("Created TTE variable '", input$tte_name, "'"),
                         type = "message")
        log_action(paste0("TTE: ", input$tte_name, " (", input$tte_unit, ")"))
      }, error = function(e) {
        showNotification(paste("TTE error:", e$message), type = "error")
      })
    })

    # --- Standardize ---
    output$zscore_preview <- renderPrint({
      req(transformed_data(), input$zscore_vars)
      cat("First 5 rows for selected variables (original vs. Z-score):\n")
      df <- transformed_data()
      lapply(input$zscore_vars, function(v) {
        x <- as.numeric(df[[v]])
        z <- as.numeric(scale(x))
        cat("\nVariable:", v, "\n")
        print(head(data.frame(Original = x, ZScore = z), 5))
      })
    })

    observeEvent(input$apply_zscore, {
      req(transformed_data(), input$zscore_vars)
      tryCatch({
        df <- transformed_data()
        for (v in input$zscore_vars) {
          new_name <- paste0("z_", v)
          df[[new_name]] <- as.numeric(scale(as.numeric(df[[v]])))
        }
        transformed_data(df)
        showNotification("Standardized variables created.", type = "message")
        log_action(paste0("Standardize: ",
                          paste(input$zscore_vars, collapse = ", ")))
      }, error = function(e) {
        showNotification(paste("Standardization error:", e$message),
                         type = "error")
      })
    })

    # --- Transform Log ---
    output$transform_log <- renderPrint({
      if (length(transform_log()) == 0) {
        cat("No transformations applied yet.")
      } else {
        cat(paste(transform_log(), collapse = "\n"))
      }
    })

    # Return the transformed dataset for use in analysis modules
    reactive({
      transformed_data()
    })
  })
}
