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
  tiers = c("critical", "clinical", "molecular"),
  allow_install = oncodash_allow_install()
)
ONCODASH_TIERS <- tier_status(ONCODASH_LOAD)
required_packages <- unique(c(
  ONCODASH_PACKAGES$critical,
  ONCODASH_PACKAGES$clinical,
  ONCODASH_PACKAGES$molecular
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

