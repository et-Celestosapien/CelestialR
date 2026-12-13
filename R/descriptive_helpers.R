# ============================================================================
# Descriptive Statistics Helpers (SPSS-style, batch-oriented)
# ============================================================================

#' Build a frequency table with missing-value reporting
freq_table <- function(x) {
  x_chr <- as.character(x)
  has_na <- any(is.na(x))
  x_chr[is.na(x)] <- "(Missing)"
  if (is.factor(x)) {
    lvls <- levels(x)
    if (has_na && !"(Missing)" %in% lvls) lvls <- c(lvls, "(Missing)")
    tbl <- as.data.frame(table(factor(x_chr, levels = lvls), useNA = "no"),
                         stringsAsFactors = FALSE)
  } else {
    tbl <- as.data.frame(table(x_chr, useNA = "no"), stringsAsFactors = FALSE)
  }
  names(tbl) <- c("Value", "Frequency")
  total_n <- length(x)
  valid_n <- sum(!is.na(x))
  tbl$Percent <- round(tbl$Frequency / total_n * 100, 1)
  valid_mask <- tbl$Value != "(Missing)"
  tbl$Valid_Percent <- NA_real_
  if (valid_n > 0) {
    tbl$Valid_Percent[valid_mask] <- round(tbl$Frequency[valid_mask] / valid_n * 100, 1)
    tbl$Cumulative_Percent <- NA_real_
    cum <- cumsum(tbl$Valid_Percent[valid_mask])
    tbl$Cumulative_Percent[valid_mask] <- round(cum, 1)
  }
  attr(tbl, "total_n") <- total_n
  attr(tbl, "valid_n") <- valid_n
  attr(tbl, "missing_n") <- total_n - valid_n
  tbl
}

#' Single numeric vector — comprehensive descriptive statistics
describe_vector <- function(x, opts = list()) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NULL)

  n <- length(x)
  m <- mean(x)
  s <- if (n > 1) sd(x) else NA_real_
  se <- if (n > 1 && !is.na(s)) s / sqrt(n) else NA_real_
  pct <- opts$percentiles %||% c(5, 10, 25, 50, 75, 90, 95)
  pct_vals <- as.numeric(quantile(x, probs = pct / 100, names = FALSE, type = 7))

  row <- data.frame(N = n, stringsAsFactors = FALSE)

  if (!isFALSE(opts$include_basic)) {
    row$Mean <- round(m, opts$digits %||% 2)
    row$SD <- round(s, opts$digits %||% 2)
    row$SEM <- round(se, opts$digits %||% 2)
  }

  if (isTRUE(opts$show_variance)) row$Variance <- round(s^2, opts$digits %||% 2)
  if (isTRUE(opts$show_sum)) row$Sum <- round(sum(x), opts$digits %||% 2)
  if (isTRUE(opts$show_minmax)) {
    row$Min <- round(min(x), opts$digits %||% 2)
    row$Max <- round(max(x), opts$digits %||% 2)
    row$Range <- round(max(x) - min(x), opts$digits %||% 2)
  }
  if (isTRUE(opts$show_median)) row$Median <- round(median(x), opts$digits %||% 2)
  if (isTRUE(opts$show_iqr)) {
    q <- quantile(x, c(0.25, 0.75), names = FALSE)
    row$Q1 <- round(q[1], opts$digits %||% 2)
    row$Q3 <- round(q[2], opts$digits %||% 2)
    row$IQR <- round(q[2] - q[1], opts$digits %||% 2)
  }
  if (isTRUE(opts$show_percentiles) && length(pct) > 0) {
    for (i in seq_along(pct)) {
      col <- paste0("P", pct[i])
      row[[col]] <- round(pct_vals[i], opts$digits %||% 2)
    }
  }
  if (isTRUE(opts$show_skew)) {
    if (n >= 3 && requireNamespace("moments", quietly = TRUE)) {
      row$Skewness <- round(moments::skewness(x), 3)
      row$Kurtosis <- round(moments::kurtosis(x), 3)
    }
  }
  if (isTRUE(opts$show_cv) && !is.na(m) && m != 0 && !is.na(s)) {
    row$CV_pct <- round(abs(s / m) * 100, 1)
  }
  if (isTRUE(opts$show_ci) && n > 1 && !is.na(se)) {
    ci <- m + c(-1, 1) * qt(0.975, df = n - 1) * se
    row$CI_Lower <- round(ci[1], opts$digits %||% 2)
    row$CI_Upper <- round(ci[2], opts$digits %||% 2)
  }
  row
}

#' Batch descriptives for multiple variables, optionally by group
describe_batch <- function(df, vars, group_col = NULL, opts = list()) {
  if (is.null(group_col) || group_col == "None" || !group_col %in% names(df)) {
    rows <- lapply(vars, function(v) {
      st <- describe_vector(df[[v]], opts)
      if (is.null(st)) return(NULL)
      cbind(Variable = v, st, stringsAsFactors = FALSE)
    })
    return(do.call(rbind, rows))
  }

  grp <- as.factor(df[[group_col]])
  rows <- list()
  for (v in vars) {
    for (g in levels(grp)) {
      idx <- !is.na(grp) & grp == g
      st <- describe_vector(df[[v]][idx], opts)
      if (is.null(st)) next
      rows[[length(rows) + 1]] <- cbind(
        Variable = v, Group = g, st, stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0) return(NULL)
  do.call(rbind, rows)
}

#' IQR-based outlier flags (SPSS Explore style)
outlier_table <- function(x, var_name = "x", k = 1.5) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[!is.na(x)]
  if (length(x) < 4) return(NULL)
  q <- quantile(x, c(0.25, 0.75), names = FALSE)
  iqr <- q[2] - q[1]
  lower <- q[1] - k * iqr
  upper <- q[2] + k * iqr
  flags <- x < lower | x > upper
  if (!any(flags)) {
    return(data.frame(
      Variable = var_name, N_Outliers = 0L,
      Lower_Fence = round(lower, 3), Upper_Fence = round(upper, 3),
      Outlier_Values = "(none)", stringsAsFactors = FALSE
    ))
  }
  data.frame(
    Variable = var_name,
    N_Outliers = sum(flags),
    Lower_Fence = round(lower, 3),
    Upper_Fence = round(upper, 3),
    Outlier_Values = paste(round(x[flags], 3), collapse = ", "),
    stringsAsFactors = FALSE
  )
}

#' Run multiple normality tests (batch-friendly)
normality_battery <- function(x, max_n = 5000) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 3) return(NULL)

  rows <- list()
  add_row <- function(test, stat, p, note = "") {
    rows[[length(rows) + 1]] <<- data.frame(
      Test = test, Statistic = round(stat, 4),
      P = format_pval(p), P_raw = p, Note = note, stringsAsFactors = FALSE
    )
  }

  if (n <= max_n) {
    sw <- tryCatch(shapiro.test(x), error = function(e) NULL)
    if (!is.null(sw)) add_row("Shapiro-Wilk", sw$statistic, sw$p.value)
  } else {
    add_row("Shapiro-Wilk", NA, NA, sprintf("Skipped (N > %s)", max_n))
  }

  if (requireNamespace("nortest", quietly = TRUE)) {
    ad <- tryCatch(nortest::ad.test(x), error = function(e) NULL)
    if (!is.null(ad)) add_row("Anderson-Darling", ad$statistic, ad$p.value)
    lillie <- tryCatch(nortest::lillie.test(x), error = function(e) NULL)
    if (!is.null(lillie)) add_row("Lilliefors (K-S)", lillie$statistic, lillie$p.value)
  }

  ks <- tryCatch(ks.test(x, "pnorm", mean(x), sd(x)), error = function(e) NULL)
  if (!is.null(ks)) add_row("Kolmogorov-Smirnov", ks$statistic, ks$p.value)

  do.call(rbind, rows)
}

#' Levene's test for homogeneity of variance across groups
levene_result <- function(df, var_col, group_col) {
  if (!requireNamespace("car", quietly = TRUE)) return(NULL)
  sub <- df[, c(var_col, group_col)]
  names(sub) <- c("value", "group")
  sub <- sub[complete.cases(sub), , drop = FALSE]
  sub$group <- as.factor(sub$group)
  if (length(unique(sub$group)) < 2) return(NULL)
  fit <- tryCatch(
    car::leveneTest(value ~ group, data = sub),
    error = function(e) NULL
  )
  if (is.null(fit)) return(NULL)
  data.frame(
    Test = "Levene's (median)",
    Statistic = round(fit$`F value`[1], 4),
    df1 = fit$Df[1], df2 = fit$Df[2],
    P = format_pval(fit$`Pr(>F)`[1]),
    P_raw = fit$`Pr(>F)`[1],
    stringsAsFactors = FALSE
  )
}

#' Simple stem-and-leaf display as a character vector (auto-scaled for continuous data)
stem_leaf_lines <- function(x, var_name = "Variable", max_lines = 30) {
  x <- sort(suppressWarnings(as.numeric(x)))
  x <- x[!is.na(x)]
  if (length(x) == 0) return(character(0))

  rng <- max(x) - min(x)
  unit <- if (rng > 200) 10 else if (rng > 20) 1 else if (rng > 2) 0.1 else 0.01
  scaled <- x / unit
  stems <- floor(scaled / 10)
  leaves <- round(scaled - stems * 10)

  stems_u <- sort(unique(stems))
  lines <- sprintf("Stem-and-Leaf: %s (N = %d, unit = %g)", var_name, length(x), unit)
  lines <- c(lines, paste(rep("-", 44), collapse = ""))
  for (s in stems_u) {
    lv <- sort(leaves[stems == s])
    lines <- c(lines, sprintf("%5d | %s", s, paste(lv, collapse = " ")))
    if (length(lines) > max_lines + 2) {
      lines <- c(lines, "... (truncated)")
      break
    }
  }
  lines
}

#' Interpret skewness in plain language
interpret_skewness <- function(var_name, skew) {
  if (is.na(skew)) return(NULL)
  msg <- if (abs(skew) < 0.5) "fairly symmetrical"
  else if (abs(skew) < 1) "moderately skewed"
  else "highly skewed"
  direction <- if (skew > 0) "positively" else "negatively"
  sprintf("%s: distribution is %s (%s, skew = %s).", var_name, msg, direction, skew)
}

#' Null-coalescing helper
`%||%` <- function(a, b) if (!is.null(a)) a else b
