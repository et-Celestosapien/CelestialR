# ============================================================================
# Manuscript-Ready Narrative Text — Propensity Score Matching
# ============================================================================

#' Propensity score matching result → manuscript paragraph(s)
psm_manuscript <- function(match_summary, bal_before, bal_after, method, ratio,
                           treatment_var, covariates, outcome_fit = NULL,
                           outcome_label = NULL) {
  if (is.null(match_summary)) return("")
  parts <- character(0)

  method_label <- switch(method,
    "nearest" = "nearest-neighbor",
    "optimal" = "optimal",
    "full" = "full",
    "genetic" = "genetic",
    method
  )

  parts <- c(parts, sprintf(
    "Propensity scores were estimated via logistic regression on %s, and %s %s:1 matching was performed on %s.",
    paste(covariates, collapse = ", "), method_label, fmt_num(ratio, 0), treatment_var
  ))

  parts <- c(parts, sprintf(
    "Before matching, %d treated and %d control patients were available; after matching, %d treated and %d control patients were retained.",
    match_summary$n_treated_before, match_summary$n_control_before,
    match_summary$n_treated_after, match_summary$n_control_after
  ))

  if (!is.null(bal_before) && !is.null(bal_after)) {
    max_before <- max(abs(bal_before), na.rm = TRUE)
    max_after <- max(abs(bal_after), na.rm = TRUE)
    parts <- c(parts, sprintf(
      "The maximum absolute standardized mean difference across covariates decreased from %s before matching to %s after matching, indicating %s.",
      fmt_num(max_before, 3), fmt_num(max_after, 3),
      if (max_after < 0.1) "adequate covariate balance" else "residual imbalance that should be interpreted with caution"
    ))
  }

  if (!is.null(outcome_fit)) {
    td <- tryCatch(broom::tidy(outcome_fit, exponentiate = TRUE, conf.int = TRUE), error = function(e) NULL)
    if (!is.null(td) && nrow(td) > 0) {
      row <- td[1, ]
      label <- outcome_label %||% "the outcome"
      parts <- c(parts, sprintf(
        "In the matched cohort, the treatment effect on %s was HR = %s (95%% CI [%s, %s], %s; standard errors clustered on matched set).",
        label, fmt_num(row$estimate, 2), fmt_num(row$conf.low, 2), fmt_num(row$conf.high, 2), apa_p(row$p.value)
      ))
    }
  }

  ms_paragraphs(parts)
}
