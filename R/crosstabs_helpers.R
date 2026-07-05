# ============================================================================
# Cross-Tabulation Helpers (SPSS-style, batch-oriented)
# ============================================================================

#' Null-coalescing helper
`%||%` <- function(a, b) if (!is.null(a)) a else b

#' Build a contingency table from two variables
make_crosstab <- function(df, row_var, col_var, include_missing = FALSE) {
  row_vals <- df[[row_var]]
  col_vals <- df[[col_var]]
  if (!include_missing) {
    ok <- complete.cases(row_vals, col_vals)
    row_vals <- row_vals[ok]
    col_vals <- col_vals[ok]
  }
  row_vals <- droplevels(as.factor(row_vals))
  col_vals <- droplevels(as.factor(col_vals))
  if (length(row_vals) == 0 || length(col_vals) == 0) return(NULL)
  table(row_vals, col_vals, dnn = c(row_var, col_var))
}

#' Observed count matrix with row/column totals as data frame
crosstab_counts_df <- function(ct) {
  ct_df <- as.data.frame.matrix(ct)
  ct_df$Total <- rowSums(ct)
  ct_df <- cbind(Category = rownames(ct_df), ct_df, stringsAsFactors = FALSE)
  total_row <- c("Total", as.list(c(colSums(ct), sum(ct))))
  rbind(ct_df, total_row)
}

#' Percentage matrix (row, column, or total)
crosstab_pct_matrix <- function(ct, pct_type = c("row", "col", "total")) {
  pct_type <- match.arg(pct_type)
  if (pct_type == "row") {
    denom <- rowSums(ct)
    pct <- sweep(ct, 1, denom, "/") * 100
  } else if (pct_type == "col") {
    denom <- colSums(ct)
    pct <- sweep(ct, 2, denom, "/") * 100
  } else {
    denom <- sum(ct)
    pct <- ct / denom * 100
  }
  pct[is.nan(pct)] <- 0
  round(pct, 1)
}

#' Format count matrix with optional inline row percentages
crosstab_display_counts <- function(ct, show_row_pct = TRUE) {
  ct_df <- as.data.frame.matrix(ct)
  if (isTRUE(show_row_pct)) {
    pct <- crosstab_pct_matrix(ct, "row")
    for (col in colnames(ct_df)) {
      ct_df[[col]] <- sprintf("%d (%.1f%%)", ct_df[[col]], pct[, col])
    }
  }
  ct_df$Total <- rowSums(ct)
  ct_df <- cbind(Category = rownames(ct_df), ct_df, stringsAsFactors = FALSE)
  total_row <- c("Total", as.list(c(colSums(ct), sum(ct))))
  rbind(ct_df, total_row)
}

#' Percentage table for display (no count column)
crosstab_pct_table <- function(ct, pct_type = "col") {
  pct <- crosstab_pct_matrix(ct, pct_type)
  pct_df <- as.data.frame.matrix(pct)
  pct_df <- cbind(Category = rownames(pct_df), pct_df, stringsAsFactors = FALSE)
  grand <- sum(ct)
  if (pct_type == "row") {
    pct_df$Total <- 100
  } else {
    pct_df$Total <- round(rowSums(ct) / grand * 100, 1)
  }
  pct_df
}

#' Expected counts from chi-square
expected_counts_df <- function(ct) {
  chi <- tryCatch(chisq.test(ct), error = function(e) NULL)
  if (is.null(chi)) return(NULL)
  exp_mat <- chi$expected
  exp_df <- as.data.frame.matrix(round(exp_mat, 2))
  exp_df <- cbind(Category = rownames(exp_df), exp_df, stringsAsFactors = FALSE)
  exp_df
}

#' Standardized residuals
std_residuals_df <- function(ct) {
  chi <- tryCatch(chisq.test(ct), error = function(e) NULL)
  if (is.null(chi)) return(NULL)
  resid <- (ct - chi$expected) / sqrt(chi$expected)
  resid_df <- as.data.frame.matrix(round(resid, 2))
  resid_df <- cbind(Category = rownames(resid_df), resid_df, stringsAsFactors = FALSE)
  resid_df
}

#' Check Pearson chi-square assumptions
chi_square_assumptions <- function(ct) {
  chi <- tryCatch(chisq.test(ct), error = function(e) NULL)
  if (is.null(chi)) {
    return(list(ok = FALSE, small_cells = NA, total_cells = NA, pct_small = NA,
                message = "Chi-square test could not be computed."))
  }
  expected <- chi$expected
  small_cells <- sum(expected < 5)
  total_cells <- length(expected)
  pct_small <- if (total_cells > 0) (small_cells / total_cells) * 100 else 0
  ok <- small_cells == 0
  msg <- if (small_cells > 0) {
    base <- sprintf("%d cells (%.1f%%) have expected counts < 5.", small_cells, pct_small)
    if (pct_small > 20) {
      paste0(base, " Consider Fisher's exact test.")
    } else {
      paste0(base, " Proceed with caution.")
    }
  } else {
    "All expected cell counts are >= 5."
  }
  list(ok = ok, small_cells = small_cells, total_cells = total_cells,
       pct_small = pct_small, message = msg)
}

#' Run selected association tests on a contingency table
crosstab_test_battery <- function(ct, tests = c("chi", "lr", "fisher", "cramer", "phi", "or")) {
  rows <- list()
  n <- sum(ct)
  if (n == 0) return(NULL)

  add_row <- function(test, statistic, df_val, p_value, extra = "") {
    rows[[length(rows) + 1]] <<- data.frame(
      Test = test,
      Statistic = if (is.na(statistic)) NA else round(statistic, 4),
      df = df_val,
      P = if (is.na(p_value)) NA else format_pval(p_value),
      P_raw = p_value,
      Note = extra,
      stringsAsFactors = FALSE
    )
  }

  if ("chi" %in% tests) {
    chi <- tryCatch(chisq.test(ct), error = function(e) NULL)
    if (!is.null(chi)) {
      add_row("Pearson Chi-Square", chi$statistic, chi$parameter, chi$p.value)
    }
  }

  if ("lr" %in% tests) {
    lr <- tryCatch({
      if (requireNamespace("DescTools", quietly = TRUE)) {
        DescTools::GTest(ct)
      } else {
        chi <- chisq.test(ct, correct = FALSE)
        list(statistic = chi$statistic, parameter = chi$parameter, p.value = chi$p.value)
      }
    }, error = function(e) NULL)
    if (!is.null(lr)) {
      add_row("Likelihood Ratio Chi-Square", lr$statistic, lr$parameter, lr$p.value)
    }
  }

  if ("fisher" %in% tests) {
    fisher <- tryCatch(
      fisher.test(ct, simulate.p.value = max(dim(ct)) > 2 || n > 2000,
                  B = 10000),
      error = function(e) NULL
    )
    if (!is.null(fisher)) {
      add_row("Fisher's Exact Test", NA, NA, fisher$p.value)
    }
  }

  if ("cramer" %in% tests && all(dim(ct) >= 2)) {
    chi_val <- tryCatch(chisq.test(ct)$statistic, error = function(e) NA)
    if (!is.na(chi_val)) {
      k <- min(dim(ct))
      cramers_v <- sqrt(chi_val / (n * (k - 1)))
      strength <- if (cramers_v < 0.1) "negligible" else if (cramers_v < 0.3) "weak"
      else if (cramers_v < 0.5) "moderate" else "strong"
      add_row("Cramér's V", cramers_v, NA, NA, strength)
    }
  }

  if ("phi" %in% tests && all(dim(ct) == c(2, 2))) {
    chi_val <- tryCatch(chisq.test(ct)$statistic, error = function(e) NA)
    if (!is.na(chi_val)) {
      phi <- sqrt(chi_val / n)
      add_row("Phi coefficient", phi, NA, NA)
    }
  }

  if ("or" %in% tests && all(dim(ct) == c(2, 2))) {
    ft <- tryCatch(fisher.test(ct), error = function(e) NULL)
    if (!is.null(ft) && !is.null(ft$estimate)) {
      ci <- ft$conf.int
      add_row(
        "Odds Ratio (2×2)",
        ft$estimate,
        NA, ft$p.value,
        sprintf("95%% CI: %.2f – %.2f", ci[1], ci[2])
      )
    }
  }

  if (length(rows) == 0) return(NULL)
  do.call(rbind, rows)
}

#' One crosstab analysis bundle
run_crosstab_pair <- function(df, row_var, col_var, opts = list(), tests = c("chi", "cramer")) {
  ct <- make_crosstab(df, row_var, col_var, include_missing = isTRUE(opts$include_missing))
  if (is.null(ct)) return(NULL)

  list(
    row_var = row_var,
    col_var = col_var,
    ct = ct,
    n = sum(ct),
    counts = crosstab_display_counts(ct, show_row_pct = isTRUE(opts$show_row_pct)),
    col_pct = if (isTRUE(opts$show_col_pct)) crosstab_pct_table(ct, "col") else NULL,
    total_pct = if (isTRUE(opts$show_total_pct)) crosstab_pct_table(ct, "total") else NULL,
    expected = if (isTRUE(opts$show_expected)) expected_counts_df(ct) else NULL,
    residuals = if (isTRUE(opts$show_residuals)) std_residuals_df(ct) else NULL,
    tests = crosstab_test_battery(ct, tests),
    assumptions = chi_square_assumptions(ct)
  )
}

#' Batch all row × column combinations (excluding identical pairs)
batch_crosstab_pairs <- function(df, row_vars, col_vars) {
  pairs <- list()
  for (rv in row_vars) {
    for (cv in col_vars) {
      if (rv == cv) next
      pairs[[length(pairs) + 1]] <- c(row = rv, col = cv)
    }
  }
  pairs
}

#' Run batch crosstabs with optional layer split
run_crosstab_batch <- function(df, row_vars, col_vars, layer_var = NULL,
                               opts = list(), tests = c("chi", "cramer")) {
  pairs <- batch_crosstab_pairs(df, row_vars, col_vars)
  if (length(pairs) == 0) return(list())

  results <- list()
  for (p in pairs) {
    key <- paste(p["row"], p["col"], sep = " × ")
    if (is.null(layer_var) || layer_var == "None" || !layer_var %in% names(df)) {
      results[[key]] <- list(
        Overall = run_crosstab_pair(df, p["row"], p["col"], opts, tests)
      )
    } else {
      layers <- sort(unique(na.omit(df[[layer_var]])))
      layer_res <- list()
      for (lv in as.character(layers)) {
        sub <- df[df[[layer_var]] == lv & !is.na(df[[layer_var]]), , drop = FALSE]
        layer_res[[paste0(layer_var, " = ", lv)]] <- run_crosstab_pair(
          sub, p["row"], p["col"], opts, tests
        )
      }
      results[[key]] <- layer_res
    }
  }
  results
}

#' Compact summary table for batch results
batch_crosstab_summary <- function(batch_results) {
  rows <- list()
  for (pair_name in names(batch_results)) {
    parts <- strsplit(pair_name, " × ", fixed = TRUE)[[1]]
    rv <- parts[1]
    cv <- parts[2]
    for (layer_name in names(batch_results[[pair_name]])) {
      res <- batch_results[[pair_name]][[layer_name]]
      if (is.null(res)) next
      chi_p <- NA
      cramer <- NA
      fisher_p <- NA
      if (!is.null(res$tests)) {
        chi_row <- res$tests[res$tests$Test == "Pearson Chi-Square", , drop = FALSE]
        if (nrow(chi_row) > 0) chi_p <- chi_row$P[1]
        fish_row <- res$tests[res$tests$Test == "Fisher's Exact Test", , drop = FALSE]
        if (nrow(fish_row) > 0) fisher_p <- fish_row$P[1]
        cram_row <- res$tests[res$tests$Test == "Cramér's V", , drop = FALSE]
        if (nrow(cram_row) > 0) cramer <- cram_row$Statistic[1]
      }
      rows[[length(rows) + 1]] <- data.frame(
        Row_Variable = rv,
        Column_Variable = cv,
        Layer = layer_name,
        N = res$n,
        ChiSq_P = chi_p,
        Fisher_P = fisher_p,
        Cramers_V = cramer,
        Assumptions = res$assumptions$message,
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0) return(NULL)
  do.call(rbind, rows)
}

#' Long-format data for ggplot bar charts
crosstab_chart_data <- function(ct, row_label, col_label) {
  ct_long <- as.data.frame(ct)
  names(ct_long) <- c("Row", "Column", "Freq")
  ct_long$RowVar <- row_label
  ct_long$ColVar <- col_label
  ct_long
}
