# ============================================================================
# Module: Data Import & Variable Management
# ============================================================================

dataImportUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "Upload Dataset", status = "primary", solidHeader = TRUE,
        width = 4,
        fileInput(ns("dataFile"), "Choose File",
                  accept = c(".sav", ".csv", ".xlsx", ".xls", ".dta", ".rds")),
        tags$small(class = "text-muted",
                   "Supported: SPSS (.sav), CSV, Excel (.xlsx), Stata (.dta), R (.rds)"),
        hr(),
        uiOutput(ns("dataset_summary"))
      ),
      box(
        title = "Variable Inspector", status = "primary", width = 8,
        withSpinner(DT::dataTableOutput(ns("var_inspector")), type = 6, color = "#7c3aed")
      )
    ),
    fluidRow(
      box(
        title = "Data Preview", status = "primary", width = 12,
        collapsible = TRUE,
        withSpinner(DT::dataTableOutput(ns("data_preview")), type = 6, color = "#7c3aed")
      )
    ),
    fluidRow(
      box(
        title = "Missing Data Summary", status = "warning", width = 12,
        collapsible = TRUE, collapsed = TRUE,
        withSpinner(plotOutput(ns("missing_plot"), height = "350px"), type = 6, color = "#7c3aed")
      )
    ),
    fluidRow(
      box(
        title = "Variable Type Management", status = "info", width = 12,
        collapsible = TRUE, collapsed = TRUE,
        p("Change variable types for analysis. Changes apply to the working copy only."),
        fluidRow(
          column(4, uiOutput(ns("type_var_select"))),
          column(4, uiOutput(ns("type_new_type"))),
          column(4, br(), actionButton(ns("apply_type"), "Apply Change",
                                       class = "btn-primary", icon = icon("exchange-alt")))
        ),
        hr(),
        verbatimTextOutput(ns("type_change_log"))
      )
    )
  )
}

dataImportServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Reactive: raw dataset
    raw_data <- reactive({
      req(input$dataFile)
      ext <- tolower(tools::file_ext(input$dataFile$name))

      tryCatch({
        df <- switch(ext,
          "sav" = haven::as_factor(haven::read_sav(input$dataFile$datapath)),
          "csv" = read.csv(input$dataFile$datapath, stringsAsFactors = FALSE),
          "xlsx" = readxl::read_excel(input$dataFile$datapath),
          "xls"  = readxl::read_excel(input$dataFile$datapath),
          "dta" = haven::as_factor(haven::read_dta(input$dataFile$datapath)),
          "rds" = readRDS(input$dataFile$datapath),
          {
            showNotification("Unsupported file format.", type = "error")
            return(NULL)
          }
        )
        showNotification(
          paste0("Loaded '", input$dataFile$name, "' — ",
                 nrow(df), " rows, ", ncol(df), " variables."),
          type = "message", duration = 5
        )
        as.data.frame(df)
      }, error = function(e) {
        showNotification(paste("Error reading file:", e$message), type = "error")
        NULL
      })
    })

    # Reactive: working dataset (with type changes applied)
    type_log <- reactiveVal(character(0))
    working_data <- reactiveVal(NULL)

    observe({
      req(raw_data())
      working_data(raw_data())
    })

    # Dataset summary card
    output$dataset_summary <- renderUI({
      req(working_data())
      df <- working_data()
      n_complete <- sum(complete.cases(df))
      n_missing <- sum(!complete.cases(df))
      pct_complete <- round(n_complete / nrow(df) * 100, 1)

      tagList(
        tags$div(
          style = "background: linear-gradient(135deg, #7c3aed, #5b21b6); color:white; padding:14px; border-radius:8px;",
          tags$h4(icon("database"), " Dataset Summary", style = "margin-top:0; color:white;"),
          tags$table(style = "width:100%; color:white; font-size:13px;",
            tags$tr(tags$td(tags$b("Observations:")), tags$td(format(nrow(df), big.mark = ","))),
            tags$tr(tags$td(tags$b("Variables:")), tags$td(ncol(df))),
            tags$tr(tags$td(tags$b("Complete cases:")), tags$td(paste0(n_complete, " (", pct_complete, "%)"))),
            tags$tr(tags$td(tags$b("Missing rows:")), tags$td(n_missing))
          )
        )
      )
    })

    # Variable inspector table
    output$var_inspector <- DT::renderDataTable({
      req(working_data())
      df <- working_data()

      var_info <- data.frame(
        Variable = names(df),
        Type = sapply(df, function(x) {
          if (is.factor(x)) "Factor"
          else if (is.numeric(x)) "Numeric"
          else if (is.character(x)) "Character"
          else if (inherits(x, "Date") || inherits(x, "POSIXt")) "Date"
          else class(x)[1]
        }),
        Missing = sapply(df, function(x) sum(is.na(x))),
        Missing_Pct = sapply(df, function(x) round(sum(is.na(x)) / length(x) * 100, 1)),
        Unique = sapply(df, function(x) length(unique(na.omit(x)))),
        Sample = sapply(df, function(x) {
          vals <- na.omit(unique(x))
          paste(head(vals, 4), collapse = ", ")
        }),
        stringsAsFactors = FALSE
      )
      names(var_info)[4] <- "Missing %"

      DT::datatable(var_info, rownames = FALSE,
                    options = list(pageLength = 15, scrollX = TRUE,
                                  dom = 'frtip'),
                    class = "compact stripe hover")
    })

    # Data preview
    output$data_preview <- DT::renderDataTable({
      req(working_data())
      DT::datatable(working_data(), rownames = FALSE,
                    options = list(pageLength = 20, scrollX = TRUE,
                                  dom = 'lfrtip'),
                    class = "compact stripe hover")
    })

    # Missing data plot
    output$missing_plot <- renderPlot({
      req(working_data())
      df <- working_data()
      miss_df <- data.frame(
        Variable = names(df),
        Count = sapply(df, function(x) sum(is.na(x))),
        stringsAsFactors = FALSE
      )
      miss_df <- miss_df[miss_df$Count > 0, ]

      if (nrow(miss_df) == 0) {
        plot.new()
        text(0.5, 0.5, "No missing data detected!", cex = 1.5, col = "#10b981")
        return()
      }

      miss_df <- miss_df[order(miss_df$Count, decreasing = TRUE), ]
      miss_df$Variable <- factor(miss_df$Variable, levels = rev(miss_df$Variable))
      miss_df$Pct <- round(miss_df$Count / nrow(df) * 100, 1)

      ggplot(miss_df, aes(x = Variable, y = Count)) +
        geom_col(fill = "#7c3aed", alpha = 0.85) +
        geom_text(aes(label = paste0(Pct, "%")), hjust = -0.2, size = 3.5, color = "#5b21b6") +
        coord_flip() +
        labs(title = "Missing Values per Variable",
             x = NULL, y = "Count of Missing Values") +
        theme_oncodash() +
        theme(panel.grid.major.y = element_blank(),
              panel.grid.major.x = element_line(color = "#f3f4f6"))
    })

    # Variable type change UI
    output$type_var_select <- renderUI({
      req(working_data())
      selectInput(ns("type_target_var"), "Select Variable:",
                  choices = names(working_data()))
    })

    output$type_new_type <- renderUI({
      req(input$type_target_var)
      selectInput(ns("type_target_type"), "Convert To:",
                  choices = c("Numeric", "Factor", "Character", "Date"))
    })

    observeEvent(input$apply_type, {
      req(working_data(), input$type_target_var, input$type_target_type)
      df <- working_data()
      var <- input$type_target_var
      new_type <- input$type_target_type

      tryCatch({
        df[[var]] <- switch(new_type,
          "Numeric"   = as.numeric(as.character(df[[var]])),
          "Factor"    = as.factor(df[[var]]),
          "Character" = as.character(df[[var]]),
          "Date"      = as.Date(df[[var]])
        )
        working_data(df)
        log_entry <- paste0("[", Sys.time(), "] ", var, " -> ", new_type)
        type_log(c(type_log(), log_entry))
        showNotification(paste0("'", var, "' converted to ", new_type), type = "message")
      }, error = function(e) {
        showNotification(paste("Conversion failed:", e$message), type = "error")
      })
    })

    output$type_change_log <- renderPrint({
      if (length(type_log()) == 0) cat("No type changes applied yet.")
      else cat(paste(type_log(), collapse = "\n"))
    })

    # Return working dataset for other modules
    return(reactive({ working_data() }))
  })
}
