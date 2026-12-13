# ============================================================================
# Manuscript-Ready Narrative Text — Survival Analysis Modules
# ============================================================================

#' Format median survival with CI for prose
ms_median_clause <- function(median, lower = NA, upper = NA, time_unit = "months") {
  to_num <- function(x) {
    if (length(x) != 1L) return(NA_real_)
    suppressWarnings(as.numeric(x))
  }
  med_num <- to_num(median)
  if (is.na(med_num) || !is.finite(med_num)) {
    return("median survival was not reached")
  }
  lo_num <- to_num(lower)
  hi_num <- to_num(upper)
  ci <- if (!is.na(lo_num) && !is.na(hi_num) && is.finite(lo_num) && is.finite(hi_num)) {
    sprintf(", 95%% CI %s–%s %s", fmt_num(lo_num), fmt_num(hi_num), time_unit)
  } else ""
  sprintf("median survival was %s %s%s", fmt_num(med_num), time_unit, ci)
}

#' One Cox coefficient row → manuscript sentence
cox_coef_sentence <- function(term, hr, lower, upper, p, direction = NULL) {
  p_num <- if (length(p) == 1L) suppressWarnings(as.numeric(p)) else NA_real_
  assoc <- if (!is.na(p_num) && p_num < 0.05) {
    "was significantly associated with"
  } else if (!is.na(p_num)) {
    "was not significantly associated with"
  } else {
    "was associated with"
  }
  dir_txt <- if (!is.null(direction) && nzchar(direction)) paste0(" ", direction) else ""
  sprintf(
    "%s %s the hazard of the outcome%s (HR = %s, 95%% CI [%s, %s], %s).",
    term, assoc, dir_txt, fmt_num(hr, 2), fmt_num(lower, 2), fmt_num(upper, 2), apa_p(p_num)
  )
}

#' Cox model fit → coefficient sentences
cox_fit_manuscript <- function(fit, intro = NULL) {
  if (is.null(fit)) return("")
  td <- tryCatch(
    broom::tidy(fit, exponentiate = TRUE, conf.int = TRUE),
    error = function(e) NULL
  )
  if (is.null(td) || nrow(td) == 0) return("")
  lines <- vapply(seq_len(nrow(td)), function(i) {
    cox_coef_sentence(
      td$term[i], td$estimate[i], td$conf.low[i], td$conf.high[i], td$p.value[i]
    )
  }, character(1))
  ms_paragraphs(intro, paste(lines, collapse = " "))
}

#' Kaplan-Meier → manuscript block
km_manuscript <- function(fit, data, formula, stratified = FALSE,
                         strata_label = NULL, time_interval = 12,
                         pval_method = "log-rank", time_unit = "months",
                         pairwise = NULL, weighted = FALSE) {
  if (is.null(fit) || is.null(data)) return("")
  parts <- character(0)
  n <- nrow(data)
  parts <- c(parts, sprintf(
    "Kaplan–Meier survival analysis was performed for %d patients with complete follow-up.",
    n
  ))

  med <- as.data.frame(survminer::surv_median(fit))
  if (nrow(med) > 0) {
    med_lines <- vapply(seq_len(nrow(med)), function(i) {
      strata <- if ("strata" %in% names(med) && !is.na(med$strata[i])) {
        gsub("^strata=", "", as.character(med$strata[i]))
      } else {
        "the overall cohort"
      }
      clause <- ms_median_clause(med$median[i], med$lower[i], med$upper[i], time_unit)
      sprintf("For %s, %s.", strata, clause)
    }, FUN.VALUE = character(1))
    parts <- c(parts, paste(med_lines, collapse = " "))
  }

  if (isTRUE(stratified)) {
    grp <- if (!is.null(strata_label) && strata_label != "None") strata_label else "strata"
    if (isTRUE(weighted)) {
      # survival::survdiff() has no weights argument, so it cannot test a
      # weighted (PSM matched/weighted) comparison — use the weighted Cox
      # model's global Wald test instead, matching the on-plot annotation.
      fit_w <- tryCatch(coxph(formula, data = data, weights = weights, cluster = subclass, robust = TRUE), error = function(e) NULL)
      s <- if (!is.null(fit_w)) tryCatch(summary(fit_w), error = function(e) NULL) else NULL
      if (!is.null(s) && !is.null(s$waldtest)) {
        p_raw <- suppressWarnings(as.numeric(unname(s$waldtest["pvalue"])))
        chisq <- unname(s$waldtest["test"])
        df_val <- unname(s$waldtest["df"])
        assoc <- if (!is.na(p_raw) && p_raw < 0.05) "differed significantly" else "did not differ significantly"
        parts <- c(parts, sprintf(
          "Survival curves %s across %s (weighted Cox model, χ²(%s) = %s, %s).",
          assoc, grp, fmt_num(df_val, 0), fmt_num(chisq, 2), apa_p(p_raw)
        ))
      }
    } else {
      test_label <- switch(
        pval_method,
        "log-rank" = "log-rank",
        "Gehan-Breslow" = "Gehan–Breslow",
        "Tarone-Ware" = "Tarone–Ware",
        pval_method
      )
      sd <- tryCatch(survdiff(formula, data = data), error = function(e) NULL)
      if (!is.null(sd)) {
        chisq <- unname(sd$chisq)
        df_val <- length(sd$n) - 1L
        p_raw <- 1 - pchisq(chisq, df_val)
        assoc <- if (!is.na(p_raw) && p_raw < 0.05) {
          "differed significantly"
        } else {
          "did not differ significantly"
        }
        parts <- c(parts, sprintf(
          "Survival curves %s across %s (χ²(%s) = %s, %s; %s test).",
          assoc, grp, fmt_num(df_val, 0), fmt_num(chisq, 2), apa_p(p_raw), test_label
        ))
      }
    }
  }

  max_time <- max(data$time, na.rm = TRUE)
  times <- unique(sort(c(
    seq(0, max_time, by = max(1, as.numeric(time_interval))),
    max_time
  )))
  times <- times[times >= 0]
  s <- tryCatch(summary(fit, times = times, extend = TRUE), error = function(e) NULL)
  if (!is.null(s) && length(s$time) > 0) {
    surv_df <- data.frame(
      time = s$time,
      surv = round(s$surv * 100, 1),
      lower = round(s$lower * 100, 1),
      upper = round(s$upper * 100, 1),
      stringsAsFactors = FALSE
    )
    if (!is.null(s$strata)) {
      surv_df$strata <- gsub("^strata=", "", s$strata)
      rate_lines <- vapply(seq_len(nrow(surv_df)), function(i) {
        sprintf(
          "%s at %s %s: %s%% (95%% CI %s–%s%%)",
          surv_df$strata[i], fmt_num(surv_df$time[i], 0), time_unit,
          fmt_num(surv_df$surv[i], 1), fmt_num(surv_df$lower[i], 1), fmt_num(surv_df$upper[i], 1)
        )
      }, FUN.VALUE = character(1))
    } else {
      rate_lines <- vapply(seq_len(nrow(surv_df)), function(i) {
        sprintf(
          "At %s %s, survival was %s%% (95%% CI %s–%s%%).",
          fmt_num(surv_df$time[i], 0), time_unit,
          fmt_num(surv_df$surv[i], 1), fmt_num(surv_df$lower[i], 1), fmt_num(surv_df$upper[i], 1)
        )
      }, FUN.VALUE = character(1))
    }
    parts <- c(parts, paste("Estimated survival rates:", paste(rate_lines, collapse = "; "), sep = " "))
  }

  if (!is.null(pairwise) && is.data.frame(pairwise) && nrow(pairwise) > 0) {
    pw_lines <- vapply(seq_len(nrow(pairwise)), function(i) {
      sprintf("%s vs %s: %s", pairwise$Comparison[i], pairwise$Reference[i], apa_p(pairwise$P_raw[i]))
    }, character(1))
    parts <- c(parts, paste(
      "Pairwise log-rank comparisons:",
      paste(pw_lines, collapse = "; "),
      sep = " "
    ))
  }

  ms_paragraphs(parts)
}

#' Pairwise log-rank table for manuscript (from pairwise_survdiff)
km_pairwise_table <- function(formula, data) {
  pw <- tryCatch(survminer::pairwise_survdiff(formula, data = data), error = function(e) NULL)
  if (is.null(pw)) return(NULL)
  pmat <- pw$p.value
  if (is.null(dim(pmat))) return(NULL)
  rows <- list()
  rnames <- rownames(pmat)
  cnames <- colnames(pmat)
  for (i in seq_along(rnames)) {
    for (j in seq_along(cnames)) {
      p <- pmat[i, j]
      if (is.na(p)) next
      rows[[length(rows) + 1L]] <- data.frame(
        Comparison = rnames[i],
        Reference = cnames[j],
        P_raw = as.numeric(p),
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0) return(NULL)
  do.call(rbind, rows)
}

#' Univariate Cox batch → manuscript
cox_uni_manuscript <- function(fits, var_names = NULL) {
  if (length(fits) == 0) return("")
  if (is.null(var_names)) var_names <- names(fits)
  blocks <- character(0)
  for (v in var_names) {
    fit <- fits[[v]]
    if (is.null(fit)) next
    blocks <- c(blocks, cox_fit_manuscript(
      fit,
      intro = sprintf("In univariate Cox regression, %s was examined.", v)
    ))
  }
  if (length(blocks) == 0) return("")
  ms_paragraphs(
    "Univariate Cox proportional hazards models were fitted separately for each predictor.",
    paste(blocks, collapse = "\n\n")
  )
}

#' Multivariate Cox → manuscript with concordance
cox_multi_manuscript <- function(fit, concordance = TRUE) {
  if (is.null(fit)) return("")
  parts <- c(cox_fit_manuscript(
    fit,
    intro = "In the multivariate Cox proportional hazards model, adjusted hazard ratios were estimated."
  ))
  if (isTRUE(concordance)) {
    c_stat <- tryCatch(summary(fit)$concordance, error = function(e) NULL)
    if (!is.null(c_stat) && length(c_stat) >= 1L) {
      parts <- c(parts, sprintf(
        "Model discrimination was acceptable (concordance index = %s).",
        fmt_num(c_stat[1], 3)
      ))
    }
  }
  ms_paragraphs(parts)
}

#' Combined Cox manuscript
cox_batch_manuscript <- function(uni_fits = NULL, uni_vars = NULL,
                                 multi_fit = NULL, show_concordance = TRUE) {
  blocks <- character(0)
  if (!is.null(uni_fits) && length(uni_fits) > 0) {
    uv <- uni_vars %||% names(uni_fits)
    uni_txt <- cox_uni_manuscript(uni_fits, uv)
    if (nzchar(uni_txt)) blocks <- c(blocks, uni_txt)
  }
  if (!is.null(multi_fit)) {
    multi_txt <- cox_multi_manuscript(multi_fit, concordance = show_concordance)
    if (nzchar(multi_txt)) blocks <- c(blocks, multi_txt)
  }
  if (length(blocks) == 0) return("")
  ms_paragraphs(blocks)
}

#' Proportional hazards (Schoenfeld) test → manuscript
ph_manuscript <- function(zph) {
  if (is.null(zph)) return("")
  tbl <- zph$table
  if (is.null(tbl) || nrow(tbl) == 0) return("")

  parts <- character(0)
  has_df <- "df" %in% colnames(tbl)
  if ("GLOBAL" %in% rownames(tbl)) {
    g_p <- suppressWarnings(as.numeric(tbl["GLOBAL", "p"]))
    g_chi <- suppressWarnings(as.numeric(tbl["GLOBAL", "chisq"]))
    g_df <- if (has_df) suppressWarnings(as.numeric(tbl["GLOBAL", "df"])) else nrow(tbl) - 1L
    conclusion <- if (!is.na(g_p) && g_p < 0.05) {
      "violated, suggesting non-proportional hazards"
    } else {
      "was not rejected"
    }
    parts <- c(parts, sprintf(
      "The global test of the proportional hazards assumption %s (χ²(%s) = %s, %s).",
      conclusion, fmt_num(g_df, 0), fmt_num(g_chi, 2), apa_p(g_p)
    ))
  }

  var_rows <- setdiff(rownames(tbl), "GLOBAL")
  if (length(var_rows) > 0) {
    var_lines <- vapply(var_rows, function(v) {
      v_p <- suppressWarnings(as.numeric(tbl[v, "p"]))
      v_chi <- suppressWarnings(as.numeric(tbl[v, "chisq"]))
      v_df <- if (has_df) suppressWarnings(as.numeric(tbl[v, "df"])) else 1
      viol <- if (!is.na(v_p) && v_p < 0.05) "suggested violation" else "did not suggest violation"
      sprintf(
        "For %s, the Schoenfeld residuals test %s (χ²(%s) = %s, %s).",
        v, viol, fmt_num(v_df, 0), fmt_num(v_chi, 2), apa_p(v_p)
      )
    }, character(1))
    parts <- c(parts, paste(var_lines, collapse = " "))
  }

  ms_paragraphs(parts)
}

#' Competing risks → manuscript
competing_risks_manuscript <- function(cr_data, cum_inc = NULL, group_var = "None",
                                       event_interest = NULL, fg_fit = NULL,
                                       times = c(12, 24, 36, 60), time_unit = "months") {
  if (is.null(cr_data) || nrow(cr_data) == 0) return("")
  parts <- character(0)

  n <- nrow(cr_data)
  evt_tab <- table(factor(cr_data$event_status, levels = c(0, 1, 2)))
  n_event <- as.integer(evt_tab["1"])
  n_comp <- as.integer(evt_tab["2"])
  n_cens <- as.integer(evt_tab["0"])
  parts <- c(parts, sprintf(
    "Competing-risks analysis included %d patients (%d events of interest, %d competing events, %d censored).",
    n, as.integer(n_event), as.integer(n_comp), as.integer(n_cens)
  ))

  if (!is.null(cum_inc) && group_var != "None") {
    gray <- tryCatch(tidycmprsk::glance(cum_inc), error = function(e) NULL)
    if (!is.null(gray) && nrow(gray) > 0) {
      p_col <- intersect(c("p.value", "p", "p_value"), names(gray))[1]
      stat_col <- intersect(c("statistic", "stat", "chi2"), names(gray))[1]
      df_col <- intersect(c("df", "parameter"), names(gray))[1]
      p_raw <- if (!is.null(p_col)) suppressWarnings(as.numeric(gray[[p_col]][1])) else NA_real_
      stat_val <- if (!is.null(stat_col)) suppressWarnings(as.numeric(gray[[stat_col]][1])) else NA_real_
      df_val <- if (!is.null(df_col)) suppressWarnings(as.numeric(gray[[df_col]][1])) else NA_real_
      assoc <- if (!is.na(p_raw) && p_raw < 0.05) {
        "differed significantly"
      } else {
        "did not differ significantly"
      }
      stat_txt <- if (!is.na(stat_val) && !is.na(df_val)) {
        sprintf("χ²(%s) = %s, ", fmt_num(df_val, 0), fmt_num(stat_val, 2))
      } else ""
      parts <- c(parts, sprintf(
        "Cumulative incidence of the event of interest %s across %s groups (%s%s).",
        assoc, group_var, stat_txt, apa_p(p_raw)
      ))
    }
  }

  ci_obj <- tryCatch(
    tidycmprsk::cuminc(Surv(time, as.factor(event_status)) ~ 1, data = cr_data),
    error = function(e) NULL
  )
  if (!is.null(ci_obj)) {
    td <- tryCatch(tidycmprsk::tidy(ci_obj, times = times), error = function(e) NULL)
    if (!is.null(td) && "outcome" %in% names(td)) {
      td <- td[as.character(td$outcome) == "1", , drop = FALSE]
    }
    if (!is.null(td) && nrow(td) > 0) {
      cif_lines <- vapply(seq_len(nrow(td)), function(i) {
        sprintf(
          "at %s %s: CIF = %s (95%% CI %s–%s)",
          fmt_num(td$time[i], 0), time_unit,
          fmt_num(td$estimate[i], 3), fmt_num(td$conf.low[i], 3), fmt_num(td$conf.high[i], 3)
        )
      }, character(1))
      parts <- c(parts, paste(
        "Overall cumulative incidence of the event of interest was",
        paste(cif_lines, collapse = "; "),
        "."
      ))
    }
  }

  if (!is.null(fg_fit)) {
    td <- tryCatch(broom::tidy(fg_fit, exponentiate = TRUE, conf.int = TRUE),
                   error = function(e) NULL)
    if (!is.null(td) && nrow(td) > 0) {
      fg_lines <- vapply(seq_len(nrow(td)), function(i) {
        sprintf(
          "%s (sHR = %s, 95%% CI [%s, %s], %s)",
          td$term[i], fmt_num(td$estimate[i], 2),
          fmt_num(td$conf.low[i], 2), fmt_num(td$conf.high[i], 2),
          apa_p(td$p.value[i])
        )
      }, character(1))
      parts <- c(parts, paste(
        "In the Fine–Gray subdistribution hazard model, covariates were associated with the event of interest as follows:",
        paste(fg_lines, collapse = "; "),
        "."
      ))
    }
  }

  ms_paragraphs(parts)
}

#' Landmark analysis → manuscript
landmark_manuscript <- function(lm_data, strata_var = "None", cox_fit = NULL,
                                km_fit = NULL, time_unit = "months") {
  if (is.null(lm_data)) return("")
  ld <- lm_data
  parts <- character(0)
  parts <- c(parts, sprintf(
    "Landmark analysis was conducted at %s %s. Of %d patients, %d were included and %d were excluded because of events before the landmark.",
    fmt_num(ld$lm_time, 0), time_unit, ld$n_total, ld$n_included, ld$n_excluded
  ))

  if (!is.null(km_fit) && strata_var != "None") {
    form <- as.formula(paste("Surv(time_from_lm, event) ~", strata_var))
    sd <- tryCatch(survdiff(form, data = ld$data), error = function(e) NULL)
    if (!is.null(sd)) {
      chisq <- unname(sd$chisq)
      df_val <- length(sd$n) - 1L
      p_raw <- 1 - pchisq(chisq, df_val)
      assoc <- if (!is.na(p_raw) && p_raw < 0.05) "differed significantly" else "did not differ significantly"
      parts <- c(parts, sprintf(
        "From the landmark onward, survival %s across %s (log-rank χ²(%s) = %s, %s).",
        assoc, strata_var, fmt_num(df_val, 0), fmt_num(chisq, 2), apa_p(p_raw)
      ))
    }
  }

  if (!is.null(cox_fit)) {
    cox_txt <- cox_fit_manuscript(
      cox_fit,
      intro = sprintf(
        "Cox regression from the landmark (%s %s) forward yielded the following estimates.",
        fmt_num(ld$lm_time, 0), time_unit
      )
    )
    if (nzchar(cox_txt)) parts <- c(parts, cox_txt)
  }

  ms_paragraphs(parts)
}

#' RMST → manuscript
rmst_manuscript <- function(result, grp_levels, tau, time_unit = "months") {
  if (is.null(result) || is.null(grp_levels) || length(grp_levels) != 2) return("")

  rmst0 <- result$RMST.arm0$rmst
  rmst1 <- result$RMST.arm1$rmst
  parts <- character(0)
  parts <- c(parts, sprintf(
    "Restricted mean survival time (RMST) was estimated up to τ = %s %s.",
    fmt_num(tau, 0), time_unit
  ))
  parts <- c(parts, sprintf(
    "RMST was %s %s (95%% CI %s–%s) for %s and %s %s (95%% CI %s–%s) for %s.",
    fmt_num(rmst0["Est."], 2), time_unit,
    fmt_num(rmst0["lower .95"], 2), fmt_num(rmst0["upper .95"], 2), grp_levels[1],
    fmt_num(rmst1["Est."], 2), time_unit,
    fmt_num(rmst1["lower .95"], 2), fmt_num(rmst1["upper .95"], 2), grp_levels[2]
  ))

  diff <- result$unadjusted.result[1, ]
  ratio <- result$unadjusted.result[2, ]
  diff_p <- suppressWarnings(as.numeric(diff[4]))
  diff_sig <- if (!is.na(diff_p) && diff_p < 0.05) {
    "statistically significant"
  } else {
    "not statistically significant"
  }
  parts <- c(parts, sprintf(
    "The RMST difference (%s − %s) was %s %s (95%% CI %s to %s; %s), which was %s.",
    grp_levels[2], grp_levels[1],
    fmt_num(diff[1], 2), time_unit,
    fmt_num(diff[2], 2), fmt_num(diff[3], 2),
    apa_p(diff_p), diff_sig
  ))
  parts <- c(parts, sprintf(
    "The RMST ratio was %s (95%% CI %s–%s; %s).",
    fmt_num(ratio[1], 3), fmt_num(ratio[2], 3), fmt_num(ratio[3], 3), apa_p(ratio[4])
  ))

  ms_paragraphs(parts)
}

#' Subgroup survival → manuscript
subgroup_manuscript <- function(results_df, treatment_var = NULL) {
  if (is.null(results_df) || nrow(results_df) == 0) return("")
  parts <- character(0)
  trt <- treatment_var %||% "treatment"

  overall <- results_df[results_df$Subgroup == "Overall", , drop = FALSE]
  if (nrow(overall) > 0) {
    row <- overall[1, , drop = FALSE]
    p_val <- suppressWarnings(as.numeric(row$p_value))
    sig <- if (!is.na(p_val) && p_val < 0.05) {
      "significant"
    } else {
      "not significant"
    }
    parts <- c(parts, sprintf(
      "Overall, %s was associated with outcome hazard (HR = %s, 95%% CI [%s, %s], %s; N = %d, events = %d), a %s effect.",
      trt, fmt_num(row$HR, 2), fmt_num(row$Lower, 2), fmt_num(row$Upper, 2),
      apa_p(p_val), as.integer(row$N), as.integer(row$Events), sig
    ))
  }

  sg_vars <- unique(results_df$Subgroup[results_df$Subgroup != "Overall"])
  if (length(sg_vars) > 0) {
    sg_lines <- character(0)
    for (sg in sg_vars) {
      sub <- results_df[results_df$Subgroup == sg, , drop = FALSE]
      int_p <- suppressWarnings(as.numeric(sub$Interaction_p[1]))
      int_txt <- if (!is.na(int_p)) {
        sprintf(" (interaction %s)", apa_p(int_p))
      } else ""
      lvl_lines <- vapply(seq_len(nrow(sub)), function(i) {
        sprintf(
          "%s: HR = %s (95%% CI %s–%s), %s, N = %d",
          sub$Level[i], fmt_num(sub$HR[i], 2),
          fmt_num(sub$Lower[i], 2), fmt_num(sub$Upper[i], 2),
          apa_p(sub$p_value[i]), as.integer(sub$N[i])
        )
      }, character(1))
      sg_lines <- c(sg_lines, sprintf("For %s%s, %s.", sg, int_txt, paste(lvl_lines, collapse = "; ")))
    }
    parts <- c(parts, paste(sg_lines, collapse = " "))
  }

  ms_paragraphs(
    "Subgroup analyses used Cox proportional hazards models within each stratum.",
    paste(parts, collapse = " ")
  )
}
