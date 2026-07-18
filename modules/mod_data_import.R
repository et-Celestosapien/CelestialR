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
                  accept = c(".sav", ".csv", ".xlsx", ".xls", ".dta")),
        tags$small(class = "text-muted",
                   "Supported: SPSS (.sav), CSV, Excel (.xlsx), Stata (.dta)"),
        hr(),
        uiOutput(ns("dataset_summary"))
      ),
      box(
        title = "Variable Inspector", status = "primary", width = 8,
        table_controls(ns, "var_inspector"),
        div(
          id = ns("cont_var_inspector"),
          withSpinner(gt_output(ns("var_inspector")), type = 6, color = "#7c3aed")
        )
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
        collapsible = TRUE,
        uiOutput(ns("missing_summary")),
        table_controls(ns, "missing_table"),
        div(
          id = ns("cont_missing_table"),
          withSpinner(gt_output(ns("missing_table")), type = 6, color = "#7c3aed")
        ),
        hr(),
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

dataImportServer <- function(id, active_dataset = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    max_import_size_mb <- 200
    max_import_rows <- 500000

    raw_data <- reactive({
      req(input$dataFile)
      ext <- tolower(tools::file_ext(input$dataFile$name))

      file_size_mb <- input$dataFile$size / (1024^2)
      if (file_size_mb > max_import_size_mb) {
        showNotification(
          sprintf("'%s' is %.0f MB, which exceeds the %d MB import limit.",
                  input$dataFile$name, file_size_mb, max_import_size_mb),
          type = "error", duration = 8
        )
        return(NULL)
      }

      tryCatch({
        df <- switch(ext,
          "sav" = haven::as_factor(haven::read_sav(input$dataFile$datapath)),
          "csv" = read.csv(input$dataFile$datapath, stringsAsFactors = FALSE),
          "xlsx" = readxl::read_excel(input$dataFile$datapath),
          "xls"  = readxl::read_excel(input$dataFile$datapath),
          "dta" = haven::as_factor(haven::read_dta(input$dataFile$datapath)),
          {
            showNotification("Unsupported file format.", type = "error")
            return(NULL)
          }
        )
        if (nrow(df) > max_import_rows) {
          showNotification(
            sprintf("'%s' has %s rows, which exceeds the %s-row import limit.",
                    input$dataFile$name, format(nrow(df), big.mark = ","),
                    format(max_import_rows, big.mark = ",")),
            type = "error", duration = 8
          )
          return(NULL)
        }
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

    type_log <- reactiveVal(character(0))
    working_data <- reactiveVal(NULL)

    observe({
      req(raw_data())
      working_data(raw_data())
    })

    display_data <- reactive({
      if (!is.null(active_dataset)) {
        ad <- tryCatch(active_dataset(), error = function(e) NULL)
        if (!is.null(ad)) return(as.data.frame(ad))
      }
      wd <- working_data()
      if (!is.null(wd)) as.data.frame(wd) else NULL
    })

    output$dataset_summary <- renderUI({
      df <- display_data()
      if (is.null(df)) {
        return(tags$div(
          class = "text-muted",
          style = "padding: 12px;",
          icon("info-circle"), " Upload a dataset to see summary statistics."
        ))
      }

      miss <- summarize_missing(df)
      tagList(
        tags$div(
          style = "background: linear-gradient(135deg, #7c3aed, #5b21b6); color:white; padding:14px; border-radius:8px;",
          tags$h4(icon("database"), " Dataset Summary", style = "margin-top:0; color:white;"),
          tags$table(style = "width:100%; color:white; font-size:13px;",
            tags$tr(tags$td(tags$b("Observations:")), tags$td(format(miss$n, big.mark = ","))),
            tags$tr(tags$td(tags$b("Variables:")), tags$td(miss$n_vars)),
            tags$tr(tags$td(tags$b("Complete cases:")),
                    tags$td(paste0(miss$n_complete, " (", miss$pct_complete, "%)"))),
            tags$tr(tags$td(tags$b("Rows with missing:")), tags$td(miss$n_incomplete))
          )
        )
      )
    })

    output$var_inspector <- render_gt({
      df <- display_data()
      validate(
        need(!is.null(df), "Upload a dataset using the file chooser to inspect variables.")
      )

      inspect_variables(df) %>%
        gt() %>%
        tab_header(title = "Variable Inspector") %>%
        fmt_number(columns = c(Missing, Unique), decimals = 0) %>%
        fmt_number(columns = `Missing %`, decimals = 1) %>%
        tab_options(table.width = pct(100))
    })

    output$data_preview <- DT::renderDataTable({
      df <- display_data()
      validate(
        need(!is.null(df), "Upload a dataset to preview rows.")
      )
      DT::datatable(df, rownames = FALSE,
                    options = list(
                      pageLength = 20, scrollX = TRUE, dom = "lfrtip",
                      columnDefs = list(list(className = "dt-nowrap", targets = "_all"))
                    ),
                    class = "compact stripe hover")
    })

    output$missing_summary <- renderUI({
      df <- display_data()
      if (is.null(df)) {
        return(tags$p(class = "text-muted",
                      icon("info-circle"),
                      " Upload a dataset to review missing values."))
      }

      miss <- summarize_missing(df)
      vars_with_miss <- sum(miss$by_variable$Missing > 0L)
      tags$div(
        class = "missing-overview",
        style = "margin-bottom: 12px;",
        fluidRow(
          column(3, tags$div(class = "small-box bg-purple",
                             tags$div(class = "inner",
                                      tags$h3(format(miss$n, big.mark = ",")),
                                      tags$p("Total rows")),
                             tags$div(class = "icon", icon("database")))),
          column(3, tags$div(class = "small-box bg-green",
                             tags$div(class = "inner",
                                      tags$h3(paste0(miss$pct_complete, "%")),
                                      tags$p("Complete cases")),
                             tags$div(class = "icon", icon("check-circle")))),
          column(3, tags$div(class = "small-box bg-yellow",
                             tags$div(class = "inner",
                                      tags$h3(format(miss$n_incomplete, big.mark = ",")),
                                      tags$p("Rows with any missing")),
                             tags$div(class = "icon", icon("exclamation-triangle")))),
          column(3, tags$div(class = "small-box bg-red",
                             tags$div(class = "inner",
                                      tags$h3(vars_with_miss),
                                      tags$p("Variables with missing")),
                             tags$div(class = "icon", icon("chart-bar"))))
        )
      )
    })

    output$missing_table <- render_gt({
      df <- display_data()
      validate(
        need(!is.null(df), "Upload a dataset to review missing values.")
      )

      miss <- summarize_missing(df)
      miss$by_variable %>%
        gt() %>%
        tab_header(title = "Missing Values by Variable") %>%
        fmt_number(columns = c(Missing, Present), decimals = 0) %>%
        fmt_number(columns = `Missing %`, decimals = 1) %>%
        tab_options(table.width = pct(100))
    })

    output$missing_plot <- renderPlot({
      df <- display_data()
      validate(
        need(!is.null(df), "Upload a dataset to review missing values.")
      )

      miss <- summarize_missing(df)
      miss_df <- miss$by_variable
      miss_df <- miss_df[miss_df$Missing > 0L, , drop = FALSE]

      if (nrow(miss_df) == 0L) {
        plot.new()
        text(0.5, 0.5, "No missing data detected!", cex = 1.5, col = "#10b981")
        return(invisible(NULL))
      }

      miss_df <- miss_df[order(miss_df$Missing, decreasing = TRUE), , drop = FALSE]
      miss_df$Variable <- factor(miss_df$Variable, levels = rev(miss_df$Variable))

      ggplot(miss_df, aes(x = Variable, y = Missing)) +
        geom_col(fill = "#7c3aed", alpha = 0.85) +
        geom_text(aes(label = paste0(`Missing %`, "%")), hjust = -0.2, size = 3.5, color = "#5b21b6") +
        coord_flip() +
        labs(
          title = "Missing Values per Variable",
          subtitle = paste0(
            format(miss$n_complete, big.mark = ","), " complete cases of ",
            format(miss$n, big.mark = ","), " rows"
          ),
          x = NULL, y = "Count of Missing Values"
        ) +
        theme_oncodash() +
        theme(
          panel.grid.major.y = element_blank(),
          panel.grid.major.x = element_line(color = "#f3f4f6")
        )
    })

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

    output$dl_tbl_var_inspector <- downloadHandler(
      filename = function() "variable_inspector.csv",
      content = function(file) {
        df <- display_data()
        req(df)
        write.csv(inspect_variables(df), file, row.names = FALSE)
      }
    )

    output$dl_tbl_missing_table <- downloadHandler(
      filename = function() "missing_data_summary.csv",
      content = function(file) {
        df <- display_data()
        req(df)
        write.csv(summarize_missing(df)$by_variable, file, row.names = FALSE)
      }
    )

    outputOptions(output, "var_inspector", suspendWhenHidden = FALSE)
    outputOptions(output, "missing_table", suspendWhenHidden = FALSE)
    outputOptions(output, "missing_plot", suspendWhenHidden = FALSE)
    outputOptions(output, "data_preview", suspendWhenHidden = FALSE)

    return(reactive({ working_data() }))
  })
}
