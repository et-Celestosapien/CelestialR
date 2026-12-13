# ============================================================================
# Helpers for the oncology study-design modules: dose-toxicity, AE summary,
# study design (CONSORT/arm balance), sample-size/power calculators, and
# the rms-based nomogram builder.
# ============================================================================

#' Fit a Cox or logistic model via rms and build a nomogram object.
#'
#' rms::datadist() requires a *global* option naming a datadist object that
#' must be resolvable by name (typically from .GlobalEnv) at both fit and
#' plot time. This wraps that global-state requirement in a single
#' on.exit-protected scope so it doesn't leak into other reactive
#' evaluations in the same R process.
build_nomogram <- function(df, form, model_type = "Cox", time_point = NULL) {
  old_datadist <- getOption("datadist")
  had_dd <- exists("celestial_nomogram_dd", envir = .GlobalEnv)
  old_dd_val <- if (had_dd) get("celestial_nomogram_dd", envir = .GlobalEnv) else NULL
  on.exit({
    if (had_dd) assign("celestial_nomogram_dd", old_dd_val, envir = .GlobalEnv)
    else if (exists("celestial_nomogram_dd", envir = .GlobalEnv)) rm("celestial_nomogram_dd", envir = .GlobalEnv)
    options(datadist = old_datadist)
  }, add = TRUE)

  dd <- rms::datadist(df)
  assign("celestial_nomogram_dd", dd, envir = .GlobalEnv)
  options(datadist = "celestial_nomogram_dd")

  if (identical(model_type, "Cox")) {
    fit <- rms::cph(form, data = df, x = TRUE, y = TRUE, surv = TRUE)
    surv_fn <- rms::Survival(fit)
    tp <- if (is.null(time_point)) stats::median(df$time, na.rm = TRUE) else time_point
    nom <- rms::nomogram(fit, fun = function(x) surv_fn(tp, x),
                          funlabel = paste0(round(tp, 1), "-unit Survival Probability"))
  } else {
    fit <- rms::lrm(form, data = df, x = TRUE, y = TRUE)
    nom <- rms::nomogram(fit, fun = plogis, funlabel = "Probability of Event")
  }
  list(nomogram = nom, fit = fit)
}

#' Extract a numeric CTCAE grade from strings like "Grade 3", "G3", "3"
parse_ctcae_grade <- function(x) {
  x <- as.character(x)
  found <- regexpr("[0-9]+", x)
  out <- rep(NA_real_, length(x))
  matched <- which(found != -1)
  out[matched] <- as.numeric(regmatches(x, found))
  out
}

#' Dose at which predicted toxicity probability = 0.5 (TD50) from a binomial
#' GLM with a single dose predictor (intercept + slope on the logit scale)
td50_from_glm <- function(fit) {
  co <- stats::coef(fit)
  if (length(co) != 2 || is.na(co[2]) || co[2] == 0) return(NA_real_)
  unname(-co[1] / co[2])
}

#' Freedman (1982) formula: required number of events for a two-arm
#' log-rank test to detect hazard ratio `hr` at the given alpha/power,
#' assuming 1:1 allocation.
freedman_events <- function(hr, alpha = 0.05, power = 0.8) {
  if (is.na(hr) || hr <= 0 || hr == 1) return(NA_real_)
  z_alpha <- stats::qnorm(1 - alpha / 2)
  z_beta <- stats::qnorm(power)
  ((z_alpha + z_beta)^2 * (hr + 1)^2) / (hr - 1)^2
}

#' Dose-toxicity correlation + logistic model → manuscript paragraph
dose_toxicity_manuscript <- function(cor_result, fit, td50, dose_var, tox_var, n) {
  if (is.null(cor_result) && is.null(fit)) return("")
  parts <- character(0)
  parts <- c(parts, sprintf(
    "The relationship between %s and %s was assessed in %d patients.",
    dose_var, tox_var, n
  ))
  if (!is.null(cor_result)) {
    parts <- c(parts, sprintf(
      "A Spearman correlation showed %s association between dose and toxicity (rho = %s, %s).",
      if (!is.na(cor_result$p.value) && cor_result$p.value < 0.05) "a statistically significant" else "no statistically significant",
      fmt_num(unname(cor_result$estimate), 2), apa_p(cor_result$p.value)
    ))
  }
  if (!is.null(fit)) {
    td <- tryCatch(broom::tidy(fit, exponentiate = TRUE, conf.int = TRUE), error = function(e) NULL)
    if (!is.null(td) && "dose" %in% td$term) {
      row <- td[td$term == "dose", ]
      parts <- c(parts, sprintf(
        "In a logistic dose-toxicity model, each unit increase in %s was associated with an odds ratio of %s (95%% CI [%s, %s], %s) for the toxicity event.",
        dose_var, fmt_num(row$estimate, 2), fmt_num(row$conf.low, 2), fmt_num(row$conf.high, 2), apa_p(row$p.value)
      ))
    }
    if (!is.na(td50)) {
      parts <- c(parts, sprintf(
        "The model-estimated dose associated with a 50%% probability of toxicity (TD50) was %s.",
        fmt_num(td50, 1)
      ))
    }
  }
  ms_paragraphs(parts)
}

#' Adverse-event incidence summary → manuscript paragraph
ae_summary_manuscript <- function(ae_tbl, high_grade_n, total_n, grade_var, arm_test = NULL) {
  if (is.null(ae_tbl) || nrow(ae_tbl) == 0) return("")
  parts <- character(0)
  parts <- c(parts, sprintf(
    "Adverse events were graded per %s. %d of %d AE events (%s%%) were grade ≥ 3.",
    grade_var, high_grade_n, total_n, fmt_num(100 * high_grade_n / total_n, 1)
  ))
  if (!is.null(arm_test) && !is.na(arm_test$p.value)) {
    parts <- c(parts, sprintf(
      "The rate of grade ≥ 3 events %s between arms by chi-square test (%s).",
      if (arm_test$p.value < 0.05) "differed significantly" else "did not differ significantly",
      apa_p(arm_test$p.value)
    ))
  }
  ms_paragraphs(parts)
}

#' Randomized-arm balance table → manuscript paragraph
study_design_manuscript <- function(arm_var, n_per_arm, flow = NULL) {
  parts <- character(0)
  if (!is.null(arm_var)) {
    parts <- c(parts, sprintf(
      "Baseline characteristics were compared across %s (%s).",
      arm_var, paste(sprintf("%s: n = %d", names(n_per_arm), n_per_arm), collapse = "; ")
    ))
  }
  if (!is.null(flow)) {
    parts <- c(parts, sprintf(
      "Of %d patients assessed for eligibility, %d were excluded and %d were randomized.",
      flow$assessed, flow$excluded, flow$randomized
    ))
  }
  ms_paragraphs(parts)
}

#' Nomogram model fit → manuscript paragraph
nomogram_manuscript <- function(fit, model_type = "Cox") {
  if (is.null(fit)) return("")
  if (identical(model_type, "Cox")) {
    c_stat <- tryCatch(summary(fit)$concordance[1], error = function(e) NA_real_)
    ms_paragraphs(sprintf(
      "A Cox proportional hazards nomogram was constructed to predict individualized survival probability (concordance index = %s).",
      fmt_num(c_stat, 3)
    ))
  } else {
    auc <- tryCatch({
      pred <- stats::fitted(fit)
      obs <- fit$model[[1]]
      as.numeric(pROC::auc(pROC::roc(obs, pred, quiet = TRUE)))
    }, error = function(e) NA_real_)
    ms_paragraphs(sprintf(
      "A logistic regression nomogram was constructed to predict individualized event probability (AUC = %s).",
      fmt_num(auc, 3)
    ))
  }
}
