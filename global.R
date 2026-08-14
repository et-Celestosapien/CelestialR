# ============================================================================
# OncoDash R — Global Configuration & Dependency Engine
# ============================================================================
# This file is sourced once on app startup. It handles:
#   1. Robust dependency management with per-package tryCatch
#   2. Helper functions shared across all modules
#   3. Global theme constants and color palettes
# ============================================================================

# ---------------------------
# 1. Dependency Engine (tiered; no auto-install in production)
# ---------------------------
app_root <- if (exists("ONCODASH_APP_ROOT", envir = .GlobalEnv)) {
  get("ONCODASH_APP_ROOT", envir = .GlobalEnv)
} else if (file.exists("global.R")) {
  normalizePath(getwd(), winslash = "/", mustWork = FALSE)
} else {
  normalizePath(".", winslash = "/", mustWork = FALSE)
}

r_dir <- file.path(app_root, "R")
if (dir.exists(r_dir)) {
  for (f in sort(list.files(r_dir, pattern = "\\.R$", full.names = TRUE))) {
    source(f, local = FALSE)
  }
}

ONCODASH_LOAD <- load_oncodash_packages(
  tiers = c("critical", "clinical"),
  allow_install = oncodash_allow_install()
)
ONCODASH_TIERS <- tier_status(ONCODASH_LOAD)
required_packages <- unique(c(
  ONCODASH_PACKAGES$critical,
  ONCODASH_PACKAGES$clinical
))
unavailable_packages <- ONCODASH_LOAD$missing

# ---------------------------
# 2. Global Theme Constants & Dynamic Engine
# ---------------------------

# Primary Theme Palettes (Synced with Core)
THEME_PALETTES <- list(
  light = list(
    bg = "#f1f5f9",
    card = "#ffffff",
    text = "#0f172a",
    text_muted = "#475569",
    border = "#e2e8f0",
    accent = "#6366f1"
  ),
  dark = list(
    bg = "#0f172a",
    card = "#1e293b",
    text = "#f1f5f9",
    text_muted = "#94a3b8",
    border = "#334155",
    accent = "#818cf8"
  )
)

# Oncology-specific semantic colors
ONCODASH_COLORS <- list(
  primary = "#6366f1",
  success = "#10b981",
  warning = "#f59e0b",
  danger  = "#ef4444",
  info    = "#3b82f6"
)

#' Unified Analysis Controls
#' Provides Run, Reset, and Abort buttons for a consistent UX
analysis_controls <- function(ns) {
  tagList(
    hr(),
    tags$div(
      class = "analysis-controls-group",
      style = "display: flex; flex-direction: column; gap: 10px;",
      actionButton(ns("run_analysis"), "Run Analysis", 
                   class = "btn-success btn-block", icon = icon("play")),
      fluidRow(
        column(6, actionButton(ns("reset_module"), "Reset", 
                               class = "btn-warning btn-sm btn-block", 
                               icon = icon("undo"))),
        column(6, actionButton(ns("abort_analysis"), "Abort", 
                               class = "btn-danger btn-sm btn-block", 
                               icon = icon("stop")))
      )
    ),
    hr()
  )
}

#' Helper to wrap a table with Download/Copy buttons
table_controls <- function(ns, id, label = "Table") {
  div(
    style = "display: flex; gap: 8px; margin-bottom: 5px;",
    downloadButton(ns(paste0("dl_tbl_", id)), "CSV",
                   class = "btn-info btn-xs"),
    actionButton(ns(paste0("copy_tbl_", id)), "Copy",
                 class = "btn-secondary btn-xs",
                 onclick = sprintf("copyTableToClipboard('%s')",
                                  ns(paste0("cont_", id))))
  )
}

#' Helper to wrap a plot with Download button
plot_controls <- function(ns, id, label = "Plot") {
  div(
    style = "margin-top: 5px; text-align: right;",
    downloadButton(ns(paste0("dl_plt_", id)), paste("Download", label),
                   class = "btn-link btn-xs")
  )
}

#' Manuscript-ready narrative panel with copy-to-clipboard
manuscript_panel <- function(ns, id, title = "Results text for your manuscript") {
  tags$div(
    class = "manuscript-panel",
    tags$div(
      class = "manuscript-panel-header",
      tags$span(class = "manuscript-panel-title", icon("file-alt"), " ", title),
      tags$div(class = "manuscript-panel-actions",
        downloadButton(ns(paste0("dl_ms_", id)), "Download .txt",
                       class = "btn-info btn-xs"),
        actionButton(ns(paste0("copy_ms_", id)), "Copy",
                     class = "btn-secondary btn-xs",
                     icon = icon("copy"),
                     onclick = sprintf("copyManuscriptText('%s')", ns(paste0("ms_text_", id))))
      )
    ),
    tags$div(
      id = ns(paste0("ms_text_", id)),
      class = "manuscript-narrative",
      uiOutput(ns(paste0("ms_render_", id)))
    )
  )
}

#' Render plain-text manuscript content inside a panel
render_manuscript_text <- function(output, id, text_reactive) {
  output[[paste0("ms_render_", id)]] <- renderUI({
    txt <- text_reactive()
    if (is.null(txt) || !nzchar(trimws(txt))) {
      return(tags$p(class = "text-muted", "No narrative available."))
    }
    tags$p(class = "manuscript-prose", txt)
  })
}

#' Wire manuscript panel render + txt download
bind_manuscript_panel <- function(output, id, text_reactive,
                                  filename = "manuscript_results.txt") {
  render_manuscript_text(output, id, text_reactive)
  output[[paste0("dl_ms_", id)]] <- downloadHandler(
    filename = function() filename,
    content = function(file) {
      txt <- text_reactive()
      if (is.null(txt)) txt <- ""
      writeLines(enc2utf8(txt), file, useBytes = TRUE)
    }
  )
}

#' Get active theme colors
get_theme_colors <- function(theme = "light") {
  # Robust check for theme selection
  if (is.null(theme) || length(theme) != 1 || !(theme %in% c("light", "dark"))) {
    theme <- "light"
  }
  THEME_PALETTES[[theme]]
}

# ggplot2 base theme for consistent plots (theme-aware)
theme_oncodash <- function(theme = "light", base_size = 12, show_grid = TRUE) {
  colors <- get_theme_colors(theme)
  
  theme_minimal(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = base_size + 4, color = colors$text),
      plot.subtitle = element_text(color = colors$text_muted, size = base_size + 1),
      axis.title = element_text(face = "bold", color = colors$text),
      axis.text = element_text(color = colors$text, face = "bold"),
      legend.title = element_text(face = "bold", color = colors$text),
      legend.text = element_text(color = colors$text_muted),
      legend.background = element_rect(fill = "transparent", color = NA),
      panel.grid.major = if (show_grid) element_line(color = colors$border, linewidth = 0.2) else element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(15, 15, 15, 15),
      plot.background = element_rect(fill = "transparent", color = NA),
      panel.background = element_rect(fill = "transparent", color = NA),
      strip.background = element_rect(fill = colors$bg, color = colors$border),
      strip.text = element_text(color = colors$text, face = "bold")
    )
}

# Oncology-specific color palettes
onco_palette <- c(
  "#7c3aed", "#3b82f6", "#10b981", "#f59e0b",
  "#ef4444", "#ec4899", "#06b6d4", "#8b5cf6",
  "#14b8a6", "#f97316"
)

# RECIST response colors
recist_colors <- c(
  "CR" = "#10b981",
  "PR" = "#3b82f6",
  "SD" = "#f59e0b",
  "PD" = "#ef4444"
)

# ---------------------------
# 3. Helper Functions
# ---------------------------

#' Get names of numeric columns
get_numeric_cols <- function(df) {
  if (is.null(df)) return(character(0))
  names(df)[sapply(df, is.numeric)]
}

#' Get names of factor or character columns
get_factor_cols <- function(df) {
  if (is.null(df)) return(character(0))
  names(df)[sapply(df, function(x) is.factor(x) || is.character(x))]
}

#' Safe package check — returns TRUE if package is available
pkg_available <- function(pkg) {
  requireNamespace(pkg, quietly = TRUE)
}

#' Shared Time/Event/Event-value picker UI, used by every survival module
survivalVarsUI <- function(ns) {
  tagList(
    uiOutput(ns("time_var_ui")),
    uiOutput(ns("event_var_ui")),
    uiOutput(ns("event_target_ui"))
  )
}

#' Wire the Time/Event/Event-value renderUI outputs onto a module's own
#' `output`, for use alongside survivalVarsUI()
register_survival_vars <- function(input, output, session, dataset) {
  ns <- session$ns
  output$time_var_ui <- renderUI({
    req(dataset())
    selectInput(ns("time_var"), "Time Variable:", choices = names(dataset()))
  })
  output$event_var_ui <- renderUI({
    req(dataset())
    selectInput(ns("event_var"), "Event Variable:", choices = names(dataset()))
  })
  output$event_target_ui <- renderUI({
    req(dataset(), input$event_var)
    vals <- unique(na.omit(dataset()[[input$event_var]]))
    selectInput(ns("event_target"), "Event Value:", choices = vals)
  })
}

#' Relevel each factor/character column in `vars` to the level chosen via
#' its `ref_<var>` input (from a reference-level picker UI), if any
apply_releveling <- function(df, vars, input) {
  for (var in vars) {
    if (is.factor(df[[var]]) || is.character(df[[var]])) {
      df[[var]] <- as.factor(df[[var]])
      ref_val <- input[[paste0("ref_", make.names(var))]]
      if (!is.null(ref_val) && ref_val %in% levels(df[[var]])) {
        df[[var]] <- relevel(df[[var]], ref = as.character(ref_val))
      }
    }
  }
  df
}

#' Build a formula from a response string and a vector of column names,
#' backtick-quoting each term so names with spaces/symbols survive.
#' env = parent.frame() is required (not reformulate()'s own default,
#' which would bind to this function's own dead frame): some model fits
#' (e.g. coxph(..., robust = TRUE)) re-derive their model frame via
#' environment(formula) to resolve weights/data, so the formula must
#' carry the caller's environment, not safe_formula()'s.
safe_formula <- function(lhs, vars) {
  reformulate(sprintf("`%s`", vars), response = lhs, env = parent.frame())
}

#' Resolve which dataset an analysis module should use: the shared working
#' dataset, or (if requested and available) the PSM module's matched/
#' weighted cohort. Returns list(data=, weights_col=) — weights_col is NULL
#' when using the plain dataset.
resolve_analysis_dataset <- function(dataset, psm_store, use_psm) {
  if (!is.null(psm_store) && isTRUE(use_psm) && isTRUE(psm_store$ready) && !is.null(psm_store$matched_data)) {
    list(data = psm_store$matched_data, weights_col = psm_store$weights_col)
  } else {
    list(data = dataset(), weights_col = NULL)
  }
}

#' Conditional "Use propensity-matched/weighted cohort" checkbox, shown
#' only once the PSM module has produced a ready cohort
psm_toggle_ui <- function(ns, psm_store) {
  renderUI({
    if (is.null(psm_store) || !isTRUE(psm_store$ready)) return(NULL)
    tagList(
      hr(),
      checkboxInput(ns("use_psm"), "Use propensity-matched/weighted cohort", value = FALSE)
    )
  })
}

#' Add median survival labels to a KM plot
add_median_labels <- function(surv_plot, fit, label_prefix = "", show_ci = FALSE) {
  med <- surv_median(fit)
  med <- med[!is.na(med$median), , drop = FALSE]
  if (nrow(med) == 0) return(surv_plot)

  if (show_ci) {
    lower_ci <- ifelse(is.na(med$lower), "NR", round(med$lower, 1))
    upper_ci <- ifelse(is.na(med$upper), "NR", round(med$upper, 1))
    med$label <- paste0(label_prefix, round(med$median, 1),
                        " (", lower_ci, "-", upper_ci, ") months")
  } else {
    med$label <- paste0(label_prefix, round(med$median, 1), " months")
  }

  if ("strata" %in% colnames(med)) {
    med$strata <- gsub(".*=", "", med$strata)
    surv_plot$plot <- surv_plot$plot +
      geom_text_repel(
        data = med, aes(x = median, y = 0.5, label = label, color = strata),
        inherit.aes = FALSE, show.legend = FALSE, nudge_y = 0.22,
        direction = "both", min.segment.length = 0, segment.linetype = "dotted",
        size = 3.5, fontface = "bold", bg.color = "white", bg.r = 0.15,
        max.overlaps = Inf
      )
  } else {
    surv_plot$plot <- surv_plot$plot +
      geom_text_repel(
        data = med, aes(x = median, y = 0.5, label = label),
        inherit.aes = FALSE, color = "black", nudge_y = 0.22,
        direction = "both", min.segment.length = 0, segment.color = "black",
        segment.linetype = "dotted", size = 3.5, fontface = "bold",
        bg.color = "white", bg.r = 0.15, max.overlaps = Inf
      )
  }
  return(surv_plot)
}

#' Proportional risk-table height from stratum count
km_auto_risk_height <- function(n_strata) {
  n <- max(1L, as.integer(n_strata))
  min(0.55, max(0.18, 0.12 + 0.09 * n))
}

#' Resolve risk-table height (auto or manual override)
km_resolve_risk_height <- function(auto, manual, n_strata) {
  if (isTRUE(auto)) {
    km_auto_risk_height(n_strata)
  } else {
    manual %||% km_auto_risk_height(n_strata)
  }
}

#' Time breaks for risk-table grid lines
km_time_breaks <- function(x_max, interval, xlim = NULL) {
  upper <- if (!is.null(xlim) && length(xlim) >= 2L) xlim[2] else x_max
  if (!is.finite(upper) || upper <= 0) upper <- 60
  interval <- max(1, as.numeric(interval %||% 12))
  seq(0, upper, by = interval)
}

#' Extract risk-table rows from a survfit object
km_risk_table_data <- function(fit, time_breaks, table_type = "absolute") {
  sm <- summary(fit, times = time_breaks, extend = TRUE)
  df <- data.frame(
    time = sm$time,
    n.risk = sm$n.risk,
    n.event = sm$n.event,
    n.censor = sm$n.censor,
    surv = sm$surv,
    lower = sm$lower,
    upper = sm$upper,
    stringsAsFactors = FALSE
  )
  if (!is.null(sm$strata)) {
    df$strata <- sub("^.*=", "", sm$strata)
  } else {
    df$strata <- "All"
  }

  df <- dplyr::group_by(df, .data$strata)
  df <- dplyr::arrange(df, .data$time)
  df <- dplyr::mutate(
    df,
    cum.n.event = cumsum(.data$n.event),
    cum.n.censor = cumsum(.data$n.censor),
    strata_size = .data$n.risk[1L]
  )
  df <- dplyr::ungroup(df)

  fmt_pct_surv <- function(x) sprintf("%.0f%%", x * 100)
  fmt_pct_risk <- function(n, denom) sprintf("%.0f%%", 100 * n / denom)
  fmt_ci <- function(lo, hi) {
    paste0(
      "[",
      ifelse(is.na(lo), "NA", sprintf("%.0f", lo * 100)),
      "-",
      ifelse(is.na(hi), "NA", sprintf("%.0f", hi * 100)),
      "%]"
    )
  }

  df$label <- switch(
    table_type,
    "absolute" = as.character(df$n.risk),
    "percentage" = fmt_pct_risk(df$n.risk, df$strata_size),
    "nrisk_pct" = paste0(df$n.risk, " (", fmt_pct_surv(df$surv), ")"),
    "nrisk_ci" = paste0(df$n.risk, " ", fmt_ci(df$lower, df$upper)),
    "pct_ci" = paste0(fmt_pct_surv(df$surv), " ", fmt_ci(df$lower, df$upper)),
    "nrisk_cumcensor" = paste0(df$n.risk, " (", df$cum.n.censor, ")"),
    "nrisk_cumevents" = paste0(df$n.risk, " (", df$cum.n.event, ")"),
    as.character(df$n.risk)
  )
  df
}

#' Theme for survminer risk table (L-shaped axes, matches app theme)
km_table_theme <- function(theme = "light", border_width = 1.2) {
  colors <- get_theme_colors(theme)
  theme_oncodash(theme, show_grid = FALSE) +
    theme(
      axis.line.x = element_line(colour = colors$text, linewidth = border_width),
      axis.line.y = element_line(colour = colors$text, linewidth = border_width),
      axis.ticks = element_line(colour = colors$text, linewidth = border_width * 0.75),
      axis.text = element_text(colour = colors$text, face = "bold"),
      axis.text.y = element_text(colour = colors$text, face = "bold", margin = margin(r = 8), hjust = 1),
      axis.title.x = element_text(colour = colors$text, face = "bold"),
      # The table's y-variable is literally "strata", which ggplot/survminer
      # otherwise labels as a rotated "Strata" axis title that collides with
      # the row labels and risk counts. Always suppress it.
      axis.title.y = element_blank(),
      legend.position = "none",
      panel.grid = element_blank()
    )
}

#' Align the left margins of the KM plot and its risk table so their panels
#' line up vertically. The main plot renders a y-axis title *and* numeric
#' tick text; the risk table only renders row (strata) labels and blanks its
#' axis title. Because of that asymmetry, giving both an identical
#' plot.margin (or sizing it off the row-label text alone, as a prior
#' version of this function did) does not make their panels start at the
#' same x position — whichever side has less axis furniture ends up
#' shifted left. This measures each one's actual rendered left-of-panel
#' width (title + text + ticks) via its gtable and pads the narrower side
#' so both panels start flush.
km_align_plot_table_margins <- function(plot, table,
                                         plot_margin = c(15, 35, 15, 15),
                                         table_margin = c(8, 35, 8, 15)) {
  gutter_width <- function(gg, m) {
    grob <- ggplotGrob(gg + theme(plot.margin = margin(m[1], m[2], m[3], m[4])))
    panel_row <- which(grob$layout$name == "panel")[1]
    if (is.na(panel_row)) return(m[4])
    panel_l <- grob$layout$l[panel_row]
    if (is.na(panel_l) || panel_l < 2) return(m[4])
    sum(grid::convertWidth(grob$widths[seq_len(panel_l - 1)], "pt", valueOnly = TRUE))
  }

  build <- function(gg, m) gg + theme(plot.margin = margin(m[1], m[2], m[3], m[4]))

  if (is.null(table)) {
    return(list(plot = build(plot, plot_margin), table = NULL))
  }

  plot_gutter <- gutter_width(plot, plot_margin)
  table_gutter <- gutter_width(table, table_margin)
  delta <- plot_gutter - table_gutter

  if (delta > 0) {
    table_margin[4] <- table_margin[4] + delta
  } else if (delta < 0) {
    plot_margin[4] <- plot_margin[4] - delta
  }

  list(plot = build(plot, plot_margin), table = build(table, table_margin))
}

#' Patch survminer risk-table cell labels to the selected Table Data type.
#'
#' survminer's own `risk.table.type` argument is silently ignored whenever
#' `risk.table` is passed as a plain logical (as this app does, since
#' showing the table is a separate checkbox from its type): internally
#' `.parse_risk_table_arg()` derives the type from `risk.table` itself and
#' resets it to "absolute" for a boolean. So every type but "absolute" is
#' recomputed here from km_risk_table_data and swapped into the table's
#' label data directly, sidestepping survminer's argument entirely.
km_patch_risk_table_labels <- function(table_gg, fit, table_type, time_breaks) {
  if (is.null(table_gg) || identical(table_type, "absolute")) {
    return(table_gg)
  }

  labels_df <- km_risk_table_data(fit, time_breaks, table_type)

  # survminer's table stores strata in "var=level" form (e.g. "strata=1"),
  # while km_risk_table_data already strips that down to the bare level
  # ("1") — normalize both sides to the same bare-level + time key before
  # looking up labels, or the join silently matches nothing and every cell
  # ends up NA.
  strip_strata <- function(x) sub("^.*=", "", as.character(x))
  join_key <- function(df) {
    strata <- if ("strata" %in% names(df)) strip_strata(df$strata) else "All"
    paste(strata, df$time)
  }

  label_lookup <- stats::setNames(labels_df$label, join_key(labels_df))

  patch <- function(df) {
    if (is.null(df) || !"llabels" %in% names(df)) return(df)
    df$llabels <- unname(label_lookup[join_key(df)])
    df
  }

  table_gg$data <- patch(table_gg$data)
  if (length(table_gg$layers) >= 1L) {
    table_gg$layers[[1L]]$data <- patch(table_gg$layers[[1L]]$data)
  }

  table_gg
}

#' P-value annotation coordinates for KM plots
km_pval_coord <- function(position, x_max) {
  x_max <- if (is.finite(x_max) && x_max > 0) x_max else 60
  switch(position,
    "Top-left" = c(x_max * 0.05, 0.95),
    "Top-center" = c(x_max * 0.45, 0.95),
    "Top-right" = c(x_max * 0.75, 0.95),
    "Bottom-left" = c(x_max * 0.05, 0.15),
    c(x_max * 0.75, 0.95)
  )
}

#' Bold axis styling for KM survival plots
km_style_km_axes <- function(plot, line_width = 1.2) {
  if (is.null(plot)) return(plot)
  plot +
    theme(
      axis.line = element_line(colour = "black", linewidth = line_width),
      axis.line.x = element_line(colour = "black", linewidth = line_width),
      axis.line.y = element_line(colour = "black", linewidth = line_width),
      axis.ticks = element_line(colour = "black", linewidth = line_width * 0.75),
      axis.ticks.length = unit(0.15, "cm")
    )
}


#' Add a prominent bold p-value annotation to a KM plot
km_add_pval_annotation <- function(plot, label, position, x_max, size = 6) {
  if (is.null(plot) || is.null(label) || !nzchar(label)) return(plot)
  coords <- km_pval_coord(position, x_max)
  plot +
    ggplot2::annotate(
      "text",
      x = coords[1], y = coords[2],
      label = label, size = size,
      fontface = "bold", hjust = 0
    )
}

#' Custom forest plot for Cox/Logistic regression
custom_forest_plot <- function(fit, title_text = "Hazard Ratios", exponentiate = TRUE) {
  tbl <- gtsummary::tbl_regression(fit, exponentiate = exponentiate)$table_body

  df <- tbl %>%
    mutate(
      y = rev(row_number()),
      HR_text = case_when(
        row_type == "label" ~ "",
        is.na(estimate) ~ "Reference",
        TRUE ~ sprintf("%.2f (%.2f\u2013%.2f)", estimate, conf.low, conf.high)
      ),
      P_text = case_when(
        row_type == "label" ~ "",
        is.na(p.value) ~ "",
        p.value < 0.001 ~ "p < 0.001",
        TRUE ~ sprintf("p = %.3f", p.value)
      ),
      label_disp = ifelse(row_type == "label",
                           as.character(label),
                           paste0("    ", label)),
      is_label = row_type == "label"
    )

  header_y <- max(df$y) + 1.5
  y_max <- header_y + 0.5
  y_min <- 0.5

  p_left <- ggplot(df, aes(y = y)) +
    geom_text(
      aes(x = 0, label = label_disp,
          fontface = ifelse(is_label, "bold", "plain")),
      hjust = 0, size = 4.5
    ) +
    annotate("text", x = 0, y = header_y, label = "Variable",
             fontface = "bold", hjust = 0, size = 5) +
    scale_y_continuous(limits = c(y_min, y_max), expand = c(0, 0)) +
    scale_x_continuous(limits = c(0, 1)) +
    theme_void() +
    theme(plot.margin = margin(t = 10, r = 0, b = 10, l = 10))

  ref_line <- ifelse(exponentiate, 1, 0)
  x_label <- ifelse(exponentiate, "Hazard Ratio (95% CI)", "Coefficient (95% CI)")

  p_mid <- ggplot(df, aes(y = y)) +
    geom_vline(xintercept = ref_line, linetype = "dashed", color = "grey50") +
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                   height = 0.2, na.rm = TRUE) +
    geom_point(aes(x = estimate), shape = 15, size = 3.5,
               color = "black", na.rm = TRUE) +
    annotate("text", x = ref_line, y = header_y, label = title_text,
             fontface = "bold", size = 5) +
    { if (exponentiate) scale_x_log10() } +
    scale_y_continuous(limits = c(y_min, y_max), expand = c(0, 0)) +
    theme_classic(base_size = 14) +
    labs(x = x_label) +
    theme(
      axis.line.y = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      axis.title.y = element_blank(),
      plot.margin = margin(t = 10, r = 0, b = 10, l = 0),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )

  hr_label <- ifelse(exponentiate, "HR (95% CI)", "Coef (95% CI)")
  p_right <- ggplot(df, aes(y = y)) +
    geom_text(aes(x = 0, label = HR_text),
              fontface = "plain", hjust = 0, size = 4.5) +
    geom_text(aes(x = 0.65, label = P_text),
              fontface = "plain", hjust = 0, size = 4.5) +
    annotate("text", x = 0, y = header_y, label = hr_label,
             fontface = "bold", hjust = 0, size = 5) +
    annotate("text", x = 0.65, y = header_y, label = "p-value",
             fontface = "bold", hjust = 0, size = 5) +
    scale_y_continuous(limits = c(y_min, y_max), expand = c(0, 0)) +
    scale_x_continuous(limits = c(0, 1.2)) +
    theme_void() +
    theme(plot.margin = margin(t = 10, r = 10, b = 10, l = 0))

  final_plot <- p_left + p_mid + p_right +
    plot_layout(widths = c(1.2, 2, 1.2)) &
    theme(plot.background = element_rect(fill = "white", color = NA))

  return(final_plot)
}

#' Create a styled info box for interpretation
interpretation_box <- function(text, type = "info") {
  color <- switch(type,
    "success" = ONCODASH_COLORS$success,
    "warning" = ONCODASH_COLORS$warning,
    "danger"  = ONCODASH_COLORS$danger,
    ONCODASH_COLORS$info
  )
  icon_name <- switch(type,
    "success" = "check-circle",
    "warning" = "exclamation-triangle",
    "danger"  = "times-circle",
    "info-circle"
  )
  tags$div(
    style = paste0(
      "background-color: ", color, "15; ",
      "border-left: 4px solid ", color, "; ",
      "padding: 12px 16px; border-radius: 4px; margin: 10px 0;"
    ),
    tags$span(
      icon(icon_name), " ",
      tags$strong("Interpretation: "),
      text
    )
  )
}

#' Format p-value for display (Vectorized)
format_pval <- function(p) {
  sapply(p, function(val) {
    if (is.na(val)) return("NA")
    if (val < 0.001) return("< 0.001")
    sprintf("%.3f", val)
  })
}

#' Suggest appropriate test based on data properties
suggest_test <- function(n_groups, is_normal, is_paired = FALSE, is_equal_var = TRUE) {
  if (n_groups == 2) {
    if (is_paired) {
      if (is_normal) return("Paired t-test")
      else return("Wilcoxon signed-rank test")
    } else {
      if (is_normal) {
        if (is_equal_var) return("Independent t-test")
        else return("Welch's t-test")
      } else {
        return("Mann-Whitney U test")
      }
    }
  } else if (n_groups >= 3) {
    if (is_normal) {
      if (is_equal_var) return("One-way ANOVA")
      else return("Welch's ANOVA")
    } else {
      return("Kruskal-Wallis test")
    }
  }
  return("Unknown — check data")
}

#' Calculate survival rates at fixed timepoints
surv_rates_at <- function(fit, times = c(12, 36, 60)) {
  s <- summary(fit, times = times, extend = TRUE)
  data.frame(
    Time = s$time,
    N_risk = s$n.risk,
    N_event = s$n.event,
    Survival = round(s$surv, 3),
    Lower_CI = round(s$lower, 3),
    Upper_CI = round(s$upper, 3),
    stringsAsFactors = FALSE
  )
}

#' S3 method for grid.draw to support ggsave for ggsurvplot objects (including risk tables)
grid.draw.ggsurvplot <- function(x) {
  survminer:::print.ggsurvplot(x, newpage = FALSE)
}

message("OncoDash R: Global environment loaded successfully.")

