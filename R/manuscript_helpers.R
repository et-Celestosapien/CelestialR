# ============================================================================
# Manuscript-Ready Narrative Text (APA-oriented, copy-paste for papers)
# ============================================================================

#' Extract numeric p-value from test row (always scalar)
test_p_raw <- function(row) {
  raw <- if ("P_raw" %in% names(row)) row[["P_raw"]] else row[["P"]]
  p <- suppressWarnings(as.numeric(raw))
  if (length(p) < 1L) return(NA_real_)
  p[[1L]]
}

#' Format p-value for manuscript (APA style)
apa_p <- function(p) {
  if (length(p) != 1) return("p = —")
  p <- suppressWarnings(as.numeric(p))
  if (is.na(p) || !is.finite(p)) return("p = —")
  if (p < 0.001) return("p < .001")
  val <- sub("^0", "", sprintf("%.3f", p))
  paste0("p = ", val)
}

#' Format a number for prose (strip trailing zeros where sensible)
fmt_num <- function(x, digits = 2) {
  if (length(x) != 1) return("—")
  num <- suppressWarnings(as.numeric(x))
  if (is.na(num) || !is.finite(num)) return("—")
  out <- format(round(num, digits), nsmall = digits, trim = TRUE)
  sub("\\.0+$", "", out)
}

#' Join narrative paragraphs
ms_paragraphs <- function(...) {
  raw <- list(...)
  parts <- character(0)
  for (item in raw) {
    if (is.null(item)) next
    parts <- c(parts, as.character(item))
  }
  parts <- parts[vapply(parts, function(x) nzchar(trimws(x)), logical(1L))]
  if (length(parts) == 0) return("")
  paste(parts, collapse = "\n\n")
}

#' Frequency table → manuscript sentence(s)
freq_manuscript <- function(freq_tbl, var_name, total_n, valid_n, missing_n) {
  df <- freq_tbl[freq_tbl$Value != "(Missing)", , drop = FALSE]
  if (nrow(df) == 0) return("")

  parts <- sprintf(
    "%s (%s%%)",
    df$Value,
    fmt_num(df$Valid_Percent, 1)
  )
  n_clause <- sprintf("N = %d", valid_n)
  if (missing_n > 0) {
    n_clause <- sprintf("%s (%d missing)", n_clause, missing_n)
  }
  ms_paragraphs(
    sprintf(
      "For %s, the sample comprised %s (%s).",
      var_name,
      paste(parts, collapse = "; "),
      n_clause
    )
  )
}

#' One descriptive stats row → manuscript sentence
desc_row_manuscript <- function(row, group_var = NULL) {
  v <- row$Variable
  prefix <- if (!is.null(group_var) && group_var != "None" && "Group" %in% names(row)) {
    sprintf("For %s = %s, ", group_var, row$Group)
  } else {
    ""
  }

  core <- character(0)
  if ("Mean" %in% names(row) && "SD" %in% names(row)) {
    mean_txt <- sprintf(
      "M = %s, SD = %s",
      fmt_num(row$Mean), fmt_num(row$SD)
    )
    if ("CI_Lower" %in% names(row) && "CI_Upper" %in% names(row)) {
      mean_txt <- sprintf(
        "%s, 95%% CI [%s, %s]",
        mean_txt, fmt_num(row$CI_Lower), fmt_num(row$CI_Upper)
      )
    }
    core <- c(core, mean_txt)
  }
  if ("Median" %in% names(row)) {
    core <- c(core, sprintf("Mdn = %s", fmt_num(row$Median)))
  }
  if ("Min" %in% names(row) && "Max" %in% names(row)) {
    core <- c(core, sprintf("range %s–%s", fmt_num(row$Min), fmt_num(row$Max)))
  }
  if ("N" %in% names(row)) {
    core <- c(core, sprintf("n = %d", as.integer(row$N)))
  }

  txt <- sprintf("%s%s (%s).", prefix, v, paste(core, collapse = ", "))
  if ("Skewness" %in% names(row)) {
    sk <- suppressWarnings(as.numeric(row$Skewness))
    if (length(sk) == 1L && !is.na(sk) && is.finite(sk) && abs(sk) >= 0.5) {
      direction <- if (sk > 0) "positively" else "negatively"
      txt <- paste0(
        txt, " ",
        sprintf(
          "The distribution was %s skewed (skewness = %s).",
          direction, fmt_num(sk, 3)
        )
      )
    }
  }
  txt
}

#' Batch descriptives → manuscript block
desc_batch_manuscript <- function(results_df, group_var = NULL) {
  if (is.null(results_df) || nrow(results_df) == 0) return("")
  lines <- vapply(seq_len(nrow(results_df)), function(i) {
    desc_row_manuscript(as.list(results_df[i, , drop = FALSE]), group_var)
  }, character(1))
  intro <- if (!is.null(group_var) && group_var != "None") {
    sprintf("Descriptive statistics are reported by %s.", group_var)
  } else {
    "Descriptive statistics for continuous variables are reported below."
  }
  ms_paragraphs(intro, paste(lines, collapse = " "))
}

#' Explore → manuscript paragraph
explore_manuscript <- function(var_name, normality = NULL, outliers = NULL,
                               levene = NULL, group_var = NULL) {
  parts <- character(0)

  if (!is.null(normality) && nrow(normality) > 0) {
    sw <- normality[normality$Test == "Shapiro-Wilk", , drop = FALSE]
    if (nrow(sw) > 0) {
      p_raw <- test_p_raw(sw)
      if (!is.na(p_raw)) {
        conclusion <- if (p_raw > 0.05) {
          "did not deviate significantly from normality"
        } else {
          "deviated significantly from normality"
        }
        parts <- c(parts, sprintf(
          "For %s, the Shapiro–Wilk test indicated the data %s (W = %s, %s).",
          var_name, conclusion, fmt_num(sw$Statistic, 3), apa_p(p_raw)
        ))
      }
    }
    other <- normality[normality$Test != "Shapiro-Wilk", , drop = FALSE]
    if (nrow(other) > 0) {
      other_lines <- apply(other, 1, function(r) {
        p_raw <- test_p_raw(r)
        if (is.na(p_raw)) return(NULL)
        sprintf("%s: statistic = %s, %s", r[["Test"]], fmt_num(r[["Statistic"]], 3), apa_p(p_raw))
      })
      other_lines <- other_lines[!sapply(other_lines, is.null)]
      if (length(other_lines) > 0) {
        parts <- c(parts, paste(other_lines, collapse = "; "))
      }
    }
  }

  if (!is.null(outliers) && nrow(outliers) > 0) {
    n_out <- outliers$N_Outliers[1]
    if (n_out > 0) {
      parts <- c(parts, sprintf(
        "Using the 1.5 × IQR rule, %d outlier(s) were identified for %s (values: %s).",
        n_out, var_name, outliers$Outlier_Values[1]
      ))
    } else {
      parts <- c(parts, sprintf(
        "No outliers were identified for %s using the 1.5 × IQR rule.",
        var_name
      ))
    }
  }

  if (!is.null(levene) && nrow(levene) > 0 && !is.null(group_var) && group_var != "None") {
    p_raw <- test_p_raw(levene[1, , drop = FALSE])
    if (!is.na(p_raw)) {
      homo <- if (p_raw > 0.05) "homogeneous" else "heterogeneous"
      parts <- c(parts, sprintf(
        "Levene's test suggested %s variances for %s across %s groups (F = %s, %s).",
        homo, var_name, group_var, fmt_num(levene$Statistic, 3), apa_p(p_raw)
      ))
    }
  }

  ms_paragraphs(parts)
}

#' Highlight largest cell proportions for crosstab prose
crosstab_distribution_sentence <- function(ct, row_var, col_var) {
  if (length(ct) == 0) return("")
  n <- sum(ct)
  ct_long <- as.data.frame(ct)
  names(ct_long) <- c("row", "col", "n")
  ct_long$pct <- round(ct_long$n / n * 100, 1)
  ct_long <- ct_long[order(-ct_long$n), , drop = FALSE]
  top <- head(ct_long, min(3, nrow(ct_long)))
  cells <- sprintf(
    "%s / %s: %d (%s%%)",
    top$row, top$col, top$n, fmt_num(top$pct, 1)
  )
  sprintf(
    "The most frequent combinations were %s (total N = %d).",
    paste(cells, collapse = "; "),
    n
  )
}

#' Crosstab result → manuscript paragraph(s)
crosstab_manuscript <- function(res, layer_name = NULL) {
  if (is.null(res)) return("")
  rv <- res$row_var
  cv <- res$col_var
  ct <- res$ct
  n <- res$n
  layer_prefix <- if (!is.null(layer_name) && layer_name != "Overall") {
    sprintf("In the subgroup %s, ", layer_name)
  } else {
    ""
  }

  parts <- character(0)
  tests <- res$tests

  chi_row <- if (!is.null(tests)) {
    tests[tests$Test == "Pearson Chi-Square", , drop = FALSE]
  } else NULL
  cram_row <- if (!is.null(tests)) {
    tests[tests$Test == "Cramér's V", , drop = FALSE]
  } else NULL
  fish_row <- if (!is.null(tests)) {
    tests[tests$Test == "Fisher's Exact Test", , drop = FALSE]
  } else NULL
  or_row <- if (!is.null(tests)) {
    tests[tests$Test == "Odds Ratio (2×2)", , drop = FALSE]
  } else NULL
  lr_row <- if (!is.null(tests)) {
    tests[tests$Test == "Likelihood Ratio Chi-Square", , drop = FALSE]
  } else NULL

  if (!is.null(chi_row) && nrow(chi_row) > 0) {
    p_raw <- test_p_raw(chi_row[1, , drop = FALSE])
    df_val <- chi_row$df[1]
    assoc <- if (!is.na(p_raw) && p_raw < 0.05) {
      "a statistically significant association"
    } else if (!is.na(p_raw)) {
      "no statistically significant association"
    } else {
      "an association"
    }
    cram_txt <- if (!is.null(cram_row) && nrow(cram_row) > 0) {
      sprintf(", Cramér's V = %s", fmt_num(cram_row$Statistic[1], 3))
    } else ""
    parts <- c(parts, sprintf(
      "%sA Pearson chi-square test of independence indicated %s between %s and %s, χ²(%s) = %s, %s%s (N = %d).",
      layer_prefix, assoc, rv, cv, fmt_num(df_val, 0),
      fmt_num(chi_row$Statistic[1], 2), apa_p(p_raw), cram_txt, n
    ))
  }

  if (!is.null(fish_row) && nrow(fish_row) > 0 && all(dim(ct) == c(2, 2))) {
    p_raw <- test_p_raw(fish_row[1, , drop = FALSE])
    if (!is.na(p_raw)) {
      parts <- c(parts, sprintf(
        "Fisher's exact test confirmed the association (%s).",
        apa_p(p_raw)
      ))
    }
  }

  if (!is.null(or_row) && nrow(or_row) > 0) {
    note <- or_row$Note[1]
    p_raw <- test_p_raw(or_row[1, , drop = FALSE])
    parts <- c(parts, sprintf(
      "The odds ratio was %s (%s; %s).",
      fmt_num(or_row$Statistic[1], 2), note, apa_p(p_raw)
    ))
  }

  if (!is.null(lr_row) && nrow(lr_row) > 0) {
    p_raw <- test_p_raw(lr_row[1, , drop = FALSE])
    parts <- c(parts, sprintf(
      "The likelihood ratio chi-square was χ²(%s) = %s, %s.",
      fmt_num(lr_row$df[1], 0), fmt_num(lr_row$Statistic[1], 2), apa_p(p_raw)
    ))
  }

  parts <- c(parts, crosstab_distribution_sentence(ct, rv, cv))

  if (!is.null(res$assumptions) && nzchar(res$assumptions$message)) {
    parts <- c(parts, paste0("Note: ", res$assumptions$message))
  }

  ms_paragraphs(parts)
}

#' Batch crosstab summary → manuscript section
crosstab_batch_manuscript <- function(batch_results) {
  if (length(batch_results) == 0) return("")
  blocks <- character(0)
  for (pair_name in names(batch_results)) {
    for (layer_name in names(batch_results[[pair_name]])) {
      res <- batch_results[[pair_name]][[layer_name]]
      if (is.null(res)) next
      blocks <- c(blocks, crosstab_manuscript(res, layer_name))
    }
  }
  if (length(blocks) == 0) return("")
  ms_paragraphs(
    "Associations between categorical variables were examined using chi-square tests.",
    paste(blocks, collapse = "\n\n")
  )
}
