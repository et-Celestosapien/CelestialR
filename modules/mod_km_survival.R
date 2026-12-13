# ============================================================================
# Module: Kaplan-Meier Survival Analysis (Refactored)
# ============================================================================

library(shiny)
library(shinydashboard)
library(survival)
library(gt)

km_palette_presets <- function() {
  list(
    "Celestial (default)" = onco_palette,
    "Nature" = c("#E64B35", "#4DBBD5", "#00A087", "#3C5488", "#F39B7F", "#8491B4"),
    "Lancet" = c("#00468B", "#ED0000", "#42B540", "#0099B4", "#925E9F", "#FDAF91"),
    "Colorblind-safe" = c("#0072B2", "#D55E00", "#009E73", "#CC79A7", "#F0E442", "#56B4E9"),
    "Greyscale" = grey.colors(8, start = 0.15, end = 0.85)
  )
}

km_resolve_palette <- function(preset, custom_colors = NULL, n = 1L) {
  presets <- km_palette_presets()
  if (identical(preset, "Custom") && length(custom_colors) > 0) {
    cols <- custom_colors[!is.na(custom_colors) & nzchar(custom_colors)]
    if (length(cols) > 0) return(cols)
  }
  chosen <- presets[[preset]] %||% onco_palette
  if (length(chosen) < n) chosen <- rep(chosen, length.out = n)
  chosen[seq_len(n)]
}

km_can_compare <- function(stratified, n_strata) {
  isTRUE(stratified) && is.numeric(n_strata) && n_strata >= 2L
}

km_compute_pval <- function(fit, method = "log-rank") {
  pv <- tryCatch(
    survminer::surv_pvalue(fit, method = method),
    error = function(e) {
      if (!identical(method, "log-rank")) {
        tryCatch(survminer::surv_pvalue(fit, method = "log-rank"), error = function(e2) NULL)
      } else {
        NULL
      }
    }
  )
  if (is.null(pv) || !is.data.frame(pv) || nrow(pv) < 1L || !"pval.txt" %in% names(pv)) {
    return(FALSE)
  }
  as.character(pv$pval.txt[[1]])
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# survival::survdiff() (used by surv_pvalue()/pairwise_survdiff()) has no
# weights argument, so it cannot legitimately test a weighted (PSM matched)
# KM comparison. Use the weighted Cox model's global Wald test instead —
# the same model that already correctly incorporates the weights.
km_compute_weighted_pval <- function(data, formula) {
  fit <- tryCatch(
    coxph(formula, data = data, weights = weights, cluster = subclass, robust = TRUE),
    error = function(e) NULL
  )
  if (is.null(fit)) return(FALSE)
  s <- tryCatch(summary(fit), error = function(e) NULL)
  if (is.null(s) || is.null(s$waldtest)) return(FALSE)
  p <- unname(s$waldtest["pvalue"])
  if (is.na(p)) return(FALSE)
  paste0("Weighted Cox p = ", format_pval(p))
}

kmSurvivalUI <- function(id) {
  ns <- NS(id)
  tagList(
    fluidRow(
      box(
        title = "KM Settings", status = "primary", solidHeader = TRUE, width = 3,
        h5("Survival Variables"),
        survivalVarsUI(ns),
        uiOutput(ns("use_psm_ui")),
        hr(),
        uiOutput(ns("strata_ui")),
        uiOutput(ns("strata_filter_ui")),
        uiOutput(ns("label_renamer_ui")),
        hr(),
        tabsetPanel(
          tabPanel("Plot", icon = icon("chart-line"),
            br(),
            textInput(ns("plot_title"), "Title", value = "Overall Survival"),
            textInput(ns("plot_subtitle"), "Subtitle (optional)", value = ""),
            textInput(ns("plot_caption"), "Caption (optional)", value = ""),
            textInput(ns("x_label"), "X-Axis", value = "Time (months)"),
            textInput(ns("y_label"), "Y-Axis", value = "Survival Probability"),
            textInput(ns("legend_title"), "Legend", value = "Strata"),
            hr(),
            fluidRow(
              column(6, numericInput(ns("plot_width"), "Width (px)", value = 850, min = 400, step = 50)),
              column(6, numericInput(ns("plot_height"), "Height (px)", value = 600, min = 400, step = 50))
            ),
            fluidRow(
              column(6, numericInput(ns("base_font_size"), "Base Font Size", value = 14, min = 8, max = 28, step = 1)),
              column(6, numericInput(ns("time_interval"), "X-Axis Tick Interval", value = 12, min = 1, step = 1))
            ),
            fluidRow(
              column(6, numericInput(ns("x_max"), "X-Axis Max (0 = auto)", value = 0, min = 0, step = 1)),
              column(6, selectInput(ns("y_scale"), "Y-Axis Scale",
                                    choices = c("Probability (0-1)" = "default",
                                                "Percentage (0-100)" = "percent")))
            )
          ),
          tabPanel("Style", icon = icon("palette"),
            br(),
            selectInput(ns("palette_preset"), "Color Palette",
                        choices = c(names(km_palette_presets()), "Custom")),
            uiOutput(ns("custom_colors_ui")),
            hr(),
            fluidRow(
              column(6, numericInput(ns("line_thickness"), "Line Width", value = 1.2, min = 0.5, max = 5, step = 0.1)),
              column(6, selectInput(ns("line_type"), "Line Type",
                                    choices = c("Solid" = "solid", "Dashed" = "dashed",
                                                "Dotted" = "dotted", "By stratum" = "strata")))
            ),
            fluidRow(
              column(6, sliderInput(ns("ci_alpha"), "CI Band Opacity", min = 0.05, max = 0.6, value = 0.2, step = 0.05)),
              column(6, selectInput(ns("ci_style"), "CI Style",
                                    choices = c("Ribbon" = "ribbon", "Step" = "steps")))
            ),
            checkboxInput(ns("show_ci"), "Show Confidence Bands", FALSE),
            checkboxInput(ns("show_grid"), "Show Grid Lines", TRUE),
            hr(),
            checkboxInput(ns("show_censor"), "Censor Marks", TRUE),
            conditionalPanel(
              condition = sprintf("input['%s'] == true", ns("show_censor")),
              fluidRow(
                column(6, numericInput(ns("censor_size"), "Censor Size", value = 3, min = 1, max = 15, step = 0.5)),
                column(6, selectInput(ns("censor_shape"), "Censor Shape",
                            choices = c("Cross (+)" = "3", "Vertical Line (|)" = "124"), selected = "3"))
              )
            )
          ),
          tabPanel("Statistics", icon = icon("calculator"),
            br(),
            checkboxInput(ns("show_pval"), "Show P-value (2+ strata)", TRUE),
            conditionalPanel(
              condition = sprintf("input['%s'] == true", ns("show_pval")),
              selectInput(ns("pval_test"), "Test",
                          choices = c("Log-rank" = "log-rank",
                                      "Gehan-Breslow (Wilcoxon)" = "Gehan-Breslow",
                                      "Tarone-Ware" = "Tarone-Ware")),
              selectInput(ns("pval_position"), "P-value Position",
                          choices = c("Bottom-left", "Top-left", "Top-center", "Top-right"),
                          selected = "Bottom-left"),
              sliderInput(ns("pval_size"), "P-value Font Size", min = 4, max = 10, value = 6.5, step = 0.5)
            ),
            hr(),
            checkboxInput(ns("show_median_lines"), "Median Survival Lines", TRUE),
            checkboxInput(ns("show_median_labels"), "Median Labels on Plot", TRUE),
            conditionalPanel(
              condition = sprintf("input['%s'] == true", ns("show_median_labels")),
              checkboxInput(ns("show_median_ci"), "Include CI in Median Labels", FALSE)
            )
          ),
          tabPanel("Legend", icon = icon("list"),
            br(),
            selectInput(ns("legend_position"), "Position",
                        choices = c("Bottom" = "bottom", "Top" = "top", "Left" = "left",
                                    "Right" = "right", "Inside (top-right)" = "inside",
                                    "Hidden" = "none")),
            selectInput(ns("legend_direction"), "Direction",
                        choices = c("Horizontal" = "horizontal", "Vertical" = "vertical")),
            sliderInput(ns("legend_text_size"), "Legend Text Size", min = 8, max = 20, value = 12, step = 1)
          ),
          tabPanel("Table", icon = icon("table"),
            br(),
            checkboxInput(ns("show_risk"), "Risk Table", TRUE),
            checkboxInput(ns("risk_height_auto"), "Auto-adjust Table Height", TRUE),
            conditionalPanel(
              condition = sprintf("!input['%s']", ns("risk_height_auto")),
              sliderInput(ns("risk_height"), "Table Height (manual)", min = 0.1, max = 0.6, value = 0.3, step = 0.05)
            ),
            numericInput(ns("table_font_size"), "Table Font Size", value = 5, min = 2, max = 10, step = 0.5),
            selectInput(ns("table_type"), "Table Data:",
                        choices = c("Number at risk" = "absolute",
                                    "Percentage" = "percentage",
                                    "Number + Percentage" = "nrisk_pct",
                                    "Number + CI (%)" = "nrisk_ci",
                                    "Percentage + CI" = "pct_ci",
                                    "Risk & Censored" = "nrisk_cumcensor",
                                    "Risk & Events" = "nrisk_cumevents")),
            checkboxInput(ns("clean_table_y"), "Hide Stratum Names in Table", FALSE),
            checkboxInput(ns("table_y_text_col"), "Color Table Rows by Stratum", TRUE)
          )
        ),
        analysis_controls(ns)
      ),
      column(9,
        box(
          title = "Kaplan-Meier Curve", status = "primary", width = 12,
          plot_controls(ns, "km_main", "Plot"),
          withSpinner(uiOutput(ns("plot_ui")), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Survival Rates at Timepoints", status = "success", width = 6,
          table_controls(ns, "surv_rates"),
          div(id = ns("cont_surv_rates"),
            withSpinner(gt_output(ns("surv_rates")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Median Survival", status = "info", width = 6,
          table_controls(ns, "median"),
          div(id = ns("cont_median"),
            withSpinner(gt_output(ns("median_table")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Life Table", status = "primary", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          withSpinner(DT::dataTableOutput(ns("life_table")), type = 6, color = "#7c3aed")
        ),
        box(
          title = "Pairwise Log-rank Comparisons", status = "warning", width = 12,
          collapsible = TRUE, collapsed = TRUE,
          table_controls(ns, "pairwise"),
          div(id = ns("cont_pairwise"),
            withSpinner(gt_output(ns("pairwise_table")), type = 6, color = "#7c3aed")
          )
        ),
        box(
          title = "Manuscript Results", status = "success", width = 12,
          manuscript_panel(ns, "km_main", "Results text for your manuscript")
        )
      )
    )
  )
}

kmSurvivalServer <- function(id, dataset, current_theme, psm_store = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # --- UI Selectors ---
    register_survival_vars(input, output, session, dataset)
    output$use_psm_ui <- psm_toggle_ui(ns, psm_store)

    output$strata_ui <- renderUI({
      req(dataset())
      selectInput(ns("strata_var"), "Stratification (Optional):",
                  choices = c("None", names(dataset())))
    })

    output$strata_filter_ui <- renderUI({
      req(dataset(), input$strata_var)
      if (isTRUE(input$strata_var == "None")) return(NULL)
      df <- as.data.frame(dataset())
      lvls <- levels(as.factor(df[[input$strata_var]]))
      selectizeInput(ns("strata_keep"), "Categories to Plot:", choices = lvls,
                     selected = lvls, multiple = TRUE)
    })

    output$label_renamer_ui <- renderUI({
      req(dataset(), input$strata_var)
      if (isTRUE(input$strata_var == "None")) return(NULL)
      df <- as.data.frame(dataset())
      lvls <- levels(as.factor(df[[input$strata_var]]))
      if (!is.null(input$strata_keep)) lvls <- intersect(lvls, input$strata_keep)
      if (length(lvls) == 0) return(NULL)
      tagList(hr(), h5("Rename Labels"),
        lapply(lvls, function(lvl) {
          textInput(ns(paste0("rename_", make.names(lvl))),
                    paste("Rename '", lvl, "':"), value = lvl)
        })
      )
    })

    output$custom_colors_ui <- renderUI({
      req(input$palette_preset == "Custom", dataset(), input$strata_var)
      if (isTRUE(input$strata_var == "None")) {
        return(helpText("Custom colors apply when a stratification variable is selected."))
      }
      df <- as.data.frame(dataset())
      lvls <- levels(as.factor(df[[input$strata_var]]))
      if (!is.null(input$strata_keep)) lvls <- intersect(lvls, input$strata_keep)
      if (length(lvls) == 0) return(NULL)
      defaults <- km_resolve_palette("Celestial (default)", n = length(lvls))
      tagList(
        hr(),
        h5("Custom Stratum Colors"),
        lapply(seq_along(lvls), function(i) {
          textInput(
            ns(paste0("color_", make.names(lvls[i]))),
            lvls[i],
            value = defaults[i],
            placeholder = "#7c3aed"
          )
        })
      )
    })

    # --- Reset Logic ---
    observeEvent(input$reset_module, {
      updateSelectInput(session, "time_var", selected = names(dataset())[1])
      updateSelectInput(session, "event_var", selected = names(dataset())[2])
      updateSelectInput(session, "strata_var", selected = "None")
    })

    # --- Prepared data ---
    km_data <- reactive({
      req(dataset(), input$time_var, input$event_var, input$event_target, input$strata_var)
      src <- resolve_analysis_dataset(dataset, psm_store, input$use_psm)
      df_raw <- as.data.frame(src$data)
      wcol <- src$weights_col

      if (isTRUE(input$strata_var == "None")) {
        df_clean <- df_raw[!is.na(df_raw[[input$time_var]]) & !is.na(df_raw[[input$event_var]]), ]
        df_plot <- data.frame(
          time = as.numeric(df_clean[[input$time_var]]),
          event = ifelse(df_clean[[input$event_var]] == input$event_target, 1, 0)
        )
        if (!is.null(wcol)) {
          df_plot$weights <- df_clean[[wcol]]
          df_plot$subclass <- df_clean$subclass
        }
        list(data = df_plot, formula = as.formula("Surv(time, event) ~ 1"), stratified = FALSE, weights_col = wcol)
      } else {
        df_clean <- df_raw[!is.na(df_raw[[input$time_var]]) &
                             !is.na(df_raw[[input$event_var]]) &
                             !is.na(df_raw[[input$strata_var]]), ]

        if (!is.null(input$strata_keep) && length(input$strata_keep) > 0) {
          df_clean <- df_clean[df_clean[[input$strata_var]] %in% input$strata_keep, ]
        }
        validate(need(nrow(df_clean) > 0, "No data after filtering."))

        df_plot <- data.frame(
          time = as.numeric(df_clean[[input$time_var]]),
          event = ifelse(df_clean[[input$event_var]] == input$event_target, 1, 0),
          strata = as.factor(as.character(df_clean[[input$strata_var]]))
        )
        if (!is.null(wcol)) {
          df_plot$weights <- df_clean[[wcol]]
          df_plot$subclass <- df_clean$subclass
        }

        lvls <- levels(df_plot$strata)
        new_labels <- sapply(lvls, function(lvl) {
          val <- input[[paste0("rename_", make.names(lvl))]]
          if (is.null(val) || isTRUE(val == "")) lvl else as.character(val[1])
        })
        levels(df_plot$strata) <- new_labels
        validate(need(length(lvls) >= 2, "Select at least 2 strata groups for comparison."))

        list(data = df_plot, formula = as.formula("Surv(time, event) ~ strata"), stratified = TRUE, weights_col = wcol)
      }
    }) %>% bindEvent(input$run_analysis)

    km_fit <- reactive({
      req(km_data())
      require_packages_ui("survminer")
      kd <- km_data()
      if (!is.null(kd$weights_col)) surv_fit(kd$formula, data = kd$data, weights = kd$data$weights)
      else surv_fit(kd$formula, data = kd$data)
    })

    # --- Plotting ---
    km_plot_obj <- reactive({
      req(km_fit(), km_data())
      require_packages_ui("survminer")
      fit <- km_fit()
      data <- km_data()$data
      n_strata <- if (km_data()$stratified) length(levels(data$strata)) else 1L

      custom_cols <- NULL
      if (identical(input$palette_preset, "Custom") && km_data()$stratified) {
        lvls <- levels(data$strata)
        custom_cols <- vapply(lvls, function(lvl) {
          val <- input[[paste0("color_", make.names(lvl))]]
          if (is.null(val) || !nzchar(val)) NA_character_ else trimws(val)
        }, character(1))
      }
      palette <- km_resolve_palette(input$palette_preset, custom_cols, n = n_strata)

      linetype <- if (identical(input$line_type, "strata")) {
        rep(c("solid", "dashed", "dotted", "dotdash", "longdash"), length.out = n_strata)
      } else {
        input$line_type
      }

      x_max <- max(data$time, na.rm = TRUE)
      xlim <- if (is.numeric(input$x_max) && input$x_max > 0) c(0, input$x_max) else NULL
      time_breaks <- km_time_breaks(x_max, input$time_interval, xlim)
      risk_height <- km_resolve_risk_height(input$risk_height_auto, input$risk_height, n_strata)

      can_compare <- km_can_compare(km_data()$stratified, n_strata)

      pval_label <- NULL
      if (isTRUE(input$show_pval) && can_compare) {
        if (!is.null(km_data()$weights_col)) {
          pval_label <- km_compute_weighted_pval(km_data()$data, km_data()$formula)
        } else if (identical(input$pval_test, "log-rank")) {
          pval_label <- km_compute_pval(fit, "log-rank")
        } else {
          pval_label <- km_compute_pval(fit, input$pval_test)
        }
        if (!is.character(pval_label) || !nzchar(pval_label)) pval_label <- NULL
      }

      legend_title <- if (can_compare) input$legend_title else NULL
      legend_arg <- if (can_compare) input$legend_position else "none"
      if (identical(legend_arg, "inside")) legend_arg <- c(0.82, 0.92)

      show_median_line <- isTRUE(input$show_median_lines) &&
        !all(is.na(surv_median(fit)$median))

      ggtheme <- theme_celestial(
        current_theme(),
        base_size = input$base_font_size,
        show_grid = input$show_grid
      ) +
        theme(
          legend.direction = input$legend_direction,
          legend.text = element_text(size = input$legend_text_size),
          legend.title = element_text(size = input$legend_text_size + 1)
        )

      if (!identical(legend_arg, "none")) {
        ggtheme <- ggtheme + theme(legend.position = if (is.numeric(legend_arg)) "none" else legend_arg)
      }

      # Always build survminer's table as "absolute" (n at risk) and let
      # km_patch_risk_table_labels overwrite the cell labels afterward for
      # every other Table Data option — survminer's own risk.table.type
      # argument is ignored when risk.table is a plain logical, so it can't
      # be trusted to select the type itself (see km_patch_risk_table_labels).
      survminer_table_type <- "absolute"

      table_theme <- km_table_theme(current_theme())

      p <- suppressWarnings(ggsurvplot(
        fit, data = data,
        title = input$plot_title,
        subtitle = if (nzchar(input$plot_subtitle %||% "")) input$plot_subtitle else NULL,
        caption = if (nzchar(input$plot_caption %||% "")) input$plot_caption else NULL,
        xlab = input$x_label,
        ylab = input$y_label,
        legend.title = legend_title,
        legend = legend_arg,
        palette = palette,
        linetype = linetype,
        size = input$line_thickness,
        break.time.by = input$time_interval,
        xlim = xlim,
        surv.scale = input$y_scale,
        conf.int = isTRUE(input$show_ci),
        conf.int.alpha = input$ci_alpha,
        conf.int.style = input$ci_style,
        pval = FALSE,
        pval.method = FALSE,
        censor = input$show_censor,
        censor.size = input$censor_size,
        censor.shape = as.numeric(input$censor_shape),
        surv.median.line = if (show_median_line) "hv" else "none",
        risk.table = isTRUE(input$show_risk),
        risk.table.height = risk_height,
        risk.table.type = survminer_table_type,
        risk.table.fontsize = input$table_font_size,
        risk.table.y.text = !input$clean_table_y,
        tables.y.text.col = input$table_y_text_col && can_compare,
        tables.theme = table_theme,
        ggtheme = ggtheme,
        ncensor.plot = FALSE
      ))

      # Force the main plot and the risk table to share the exact same
      # x-axis breaks/limits. survminer can otherwise pick a "pretty" break
      # sequence for the plot (e.g. every 40) that differs from the
      # break.time.by sequence used to build the table (e.g. every 12),
      # especially once a manual xlim is supplied — leaving the risk table
      # visibly out of alignment with the curve above it.
      x_scale_limits <- if (!is.null(xlim)) xlim else c(0, x_max)
      x_scale <- scale_x_continuous(
        breaks = time_breaks,
        limits = x_scale_limits,
        # Generous left/right expansion: the risk-table's count labels are
        # centered on each break (including x = 0), so a tight expansion
        # clips the leading digit off the first time point's number.
        expand = expansion(mult = c(0.06, 0.06))
      )

      ink <- get_theme_colors(current_theme())$text
      p$plot <- km_style_km_axes(p$plot, color = ink) + x_scale
      if (!is.null(pval_label)) {
        p$plot <- km_add_pval_annotation(
          p$plot,
          label = pval_label,
          position = input$pval_position,
          x_max = if (is.null(xlim)) x_max else xlim[2],
          size = input$pval_size, color = ink
        )
      }

      # The plot and table are two independently-laid-out ggplot objects —
      # survminer does not reconcile their outer plot.margin against one
      # another, so their panels (and therefore the x = 0 gridlines) drift
      # out of vertical alignment unless we measure and match their actual
      # rendered left gutters (see km_align_plot_table_margins).
      if (input$show_risk && !is.null(p$table)) {
        p$table <- km_patch_risk_table_labels(p$table, fit, input$table_type, time_breaks)
        p$table <- p$table + table_theme + x_scale + coord_cartesian(clip = "off")
        # survminer draws the counts in black whatever the theme
        if (length(p$table$layers) >= 1L) p$table$layers[[1L]]$aes_params$colour <- ink

        aligned <- km_align_plot_table_margins(p$plot, p$table)
        p$plot <- aligned$plot
        p$table <- aligned$table
      } else {
        p$plot <- p$plot + theme(plot.margin = margin(15, 35, 15, 15))
      }

      if (input$show_median_labels && pkg_available("ggrepel")) {
        p <- add_median_labels(p, fit, show_ci = input$show_median_ci)
      }

      p
    })

    output$plot_ui <- renderUI({
      h <- if (is.numeric(input$plot_height) && is.finite(input$plot_height) && input$plot_height > 0) {
        input$plot_height
      } else {
        600
      }
      plotOutput(ns("km_plot"), height = paste0(h, "px"), width = "100%")
    })

    output$km_plot <- renderPlot({
      req(km_plot_obj())
      print(km_plot_obj())
    }, bg = "transparent")

    # --- Tables ---
    surv_rates_df <- reactive({
      req(km_fit(), km_data())
      max_t <- max(km_data()$data$time, na.rm = TRUE)
      interval <- max(1, as.numeric(input$time_interval %||% 12))
      s <- summary(km_fit(), times = seq(0, max_t, by = interval), extend = TRUE)
      tbl <- data.frame(
        time = s$time,
        n.risk = s$n.risk,
        surv = round(s$surv * 100, 1),
        ci = paste0("(", round(s$lower * 100, 1), "-", round(s$upper * 100, 1), ")"),
        stringsAsFactors = FALSE
      )
      if (!is.null(s$strata)) {
        tbl$strata <- gsub("^strata=", "", as.character(s$strata))
      }
      tbl
    })

    output$surv_rates <- render_gt({
      req(surv_rates_df())
      surv_rates_df() %>% gt()
    })

    output$median_table <- render_gt({
      req(km_fit())
      as.data.frame(surv_median(km_fit())) %>% gt()
    })

    output$pairwise_table <- render_gt({
      req(km_data()$stratified)
      if (!is.null(km_data()$weights_col)) {
        validate(need(FALSE, "Pairwise log-rank comparisons are not available for the weighted/matched cohort (survdiff does not support weights)."))
      }
      pw <- pairwise_survdiff(km_data()$formula, data = km_data()$data)
      as.data.frame(pw$p.value) %>% gt()
    })

    # --- Global Controls Server ---
    output$dl_plt_km_main <- downloadHandler(
      filename = function() "km_plot.png",
      content = function(file) {
        res <- km_plot_obj()
        ggsave(
          file, plot = res,
          width = input$plot_width / 96,
          height = input$plot_height / 96,
          dpi = 150
        )
      }
    )

    output$dl_tbl_surv_rates <- downloadHandler(
      filename = function() "survival_rates.csv",
      content = function(file) {
        req(surv_rates_df())
        write.csv(surv_rates_df(), file, row.names = FALSE)
      }
    )

    output$dl_tbl_median <- downloadHandler(
      filename = function() "median_survival.csv",
      content = function(file) write.csv(surv_median(km_fit()), file)
    )

    output$dl_tbl_pairwise <- downloadHandler(
      filename = function() "pairwise_logrank.csv",
      content = function(file) {
        req(is.null(km_data()$weights_col))
        pw <- pairwise_survdiff(km_data()$formula, data = km_data()$data)
        write.csv(as.data.frame(pw$p.value), file)
      }
    )

    km_manuscript_text <- reactive({
      req(km_fit(), km_data())
      kd <- km_data()
      pw <- if (isTRUE(kd$stratified) && is.null(kd$weights_col)) {
        km_pairwise_table(kd$formula, kd$data)
      } else {
        NULL
      }
      km_manuscript(
        fit = km_fit(),
        data = kd$data,
        formula = kd$formula,
        stratified = kd$stratified,
        strata_label = input$strata_var,
        time_interval = input$time_interval,
        pval_method = input$pval_test %||% "log-rank",
        pairwise = pw,
        weighted = !is.null(kd$weights_col)
      )
    }) %>% bindEvent(input$run_analysis, ignoreNULL = FALSE)

    bind_manuscript_panel(output, "km_main", km_manuscript_text, "km_survival_manuscript.txt")
  })
}
