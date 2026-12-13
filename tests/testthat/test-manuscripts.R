library(testthat)

test_that("B1: apa_p and manuscript helpers handle numeric and character p-values", {
  expect_equal(apa_p(0.0001), "p < .001")
  expect_equal(apa_p("0.0001"), "p < .001")
  expect_equal(apa_p("0.0234"), "p = .023")
  expect_equal(apa_p(NA_character_), "p = —")
  expect_equal(apa_p("not-a-number"), "p = —")

  sent_sig <- cox_coef_sentence("sex", "0.59", "0.42", "0.82", "0.0004")
  expect_match(sent_sig, "was significantly associated with")
  expect_match(sent_sig, "p < \\.001")

  sent_ns <- cox_coef_sentence("age", "1.01", "0.99", "1.03", "0.245")
  expect_match(sent_ns, "was not significantly associated with")
  expect_match(sent_ns, "p = \\.245")

  skip_if_not(requireNamespace("survival", quietly = TRUE))
  skip_if_not(requireNamespace("broom", quietly = TRUE))

  lung <- survival::lung
  fit <- survival::coxph(survival::Surv(time, status == 2) ~ age + sex, data = lung)
  cox_txt <- cox_fit_manuscript(fit)
  expect_type(cox_txt, "character")
  expect_true(nzchar(cox_txt))
  expect_match(cox_txt, "age")
  expect_match(cox_txt, "sex")
  expect_match(cox_txt, "HR = ")

  sg_df <- data.frame(
    Subgroup = c("Overall", "sex", "sex"),
    Level = c("All Patients", "Male", "Female"),
    N = c(nrow(lung), sum(lung$sex == 1), sum(lung$sex == 2)),
    Events = c(sum(lung$status == 2), sum(lung$status == 2 & lung$sex == 1),
               sum(lung$status == 2 & lung$sex == 2)),
    HR = c(0.59, 1.02, 0.98),
    Lower = c(0.42, 0.99, 0.94),
    Upper = c(0.82, 1.05, 1.02),
    p_value = c(0.0015, 0.18, 0.41),
    Interaction_p = c(NA_real_, 0.32, 0.32),
    stringsAsFactors = FALSE
  )
  sg_txt <- subgroup_manuscript(sg_df, treatment_var = "sex")
  expect_type(sg_txt, "character")
  expect_true(nzchar(sg_txt))
  expect_match(sg_txt, "Overall")
  expect_match(sg_txt, "Male: HR = 1\\.02")
  expect_match(sg_txt, "interaction p = \\.320")
})

test_that("B2: desc_row_manuscript and desc_batch_manuscript coerce character skewness", {
  row_chr <- list(
    Variable = "age",
    N = "228",
    Mean = "62.45",
    SD = "9.07",
    Skewness = "-0.85"
  )
  row_txt <- desc_row_manuscript(row_chr)
  expect_match(row_txt, "negatively skewed")
  expect_match(row_txt, "skewness = -0\\.85")

  skip_if_not(requireNamespace("survival", quietly = TRUE))
  lung <- survival::lung
  batch_df <- describe_batch(
    lung,
    c("age", "time", "wt.loss"),
    opts = list(show_minmax = TRUE, show_median = TRUE, show_skew = TRUE)
  )
  if (!"Skewness" %in% names(batch_df)) {
    batch_df$Skewness <- c(-0.3, 0.9, 1.1)
  }
  batch_txt <- desc_batch_manuscript(batch_df)
  expect_type(batch_txt, "character")
  expect_true(nzchar(batch_txt))
  expect_match(batch_txt, "age")
  expect_match(batch_txt, "time")
})

test_that("B3: ph_manuscript indexes cox.zph matrix without rho", {
  skip_if_not(requireNamespace("survival", quietly = TRUE))

  lung <- survival::lung
  fit <- survival::coxph(survival::Surv(time, status == 2) ~ age + sex, data = lung)
  zph <- survival::cox.zph(fit)
  txt <- ph_manuscript(zph)

  expect_type(txt, "character")
  expect_true(nzchar(txt))
  expect_match(txt, "global test")
  expect_match(txt, "age")
  expect_match(txt, "sex")
  expect_false(grepl("ρ =", txt, fixed = TRUE))
})

test_that("B4: km_pairwise_table extracts all lower-triangular non-NA pairs", {
  skip_if_not(requireNamespace("survival", quietly = TRUE))
  skip_if_not(requireNamespace("survminer", quietly = TRUE))

  lung <- survival::lung
  lung_sub <- lung[!is.na(lung$ph.ecog) & lung$ph.ecog %in% c(0, 1, 2), , drop = FALSE]
  lung_sub$event <- ifelse(lung_sub$status == 2, 1, 0)
  lung_sub$ecog <- factor(
    paste0("ECOG_", lung_sub$ph.ecog),
    levels = c("ECOG_0", "ECOG_1", "ECOG_2")
  )

  form <- survival::Surv(time, event) ~ ecog
  pw <- km_pairwise_table(form, data = lung_sub)

  expect_s3_class(pw, "data.frame")
  expect_equal(nrow(pw), 3L)
  expect_true(all(c("Comparison", "Reference", "P_raw") %in% names(pw)))
  expect_true(is.numeric(pw$P_raw))
  expect_false(any(is.na(pw$P_raw)))

  fit <- survminer::surv_fit(form, data = lung_sub)
  km_txt <- km_manuscript(
    fit = fit,
    data = lung_sub,
    formula = form,
    stratified = TRUE,
    strata_label = "ecog",
    time_interval = 200,
    pairwise = pw
  )
  expect_match(km_txt, "Pairwise log-rank comparisons:")
})

test_that("B5: mod_km_survival surv_rates table and CSV download work with no strata", {
  skip_if_not(requireNamespace("shiny", quietly = TRUE))
  skip_if_not(requireNamespace("shinydashboard", quietly = TRUE))
  skip_if_not(requireNamespace("survival", quietly = TRUE))
  skip_if_not(requireNamespace("survminer", quietly = TRUE))
  skip_if_not(requireNamespace("gt", quietly = TRUE))

  root_dir <- if (exists("CELESTIAL_APP_ROOT", envir = .GlobalEnv)) {
    get("CELESTIAL_APP_ROOT", envir = .GlobalEnv)
  } else {
    detect_app_root()
  }
  if (!exists("kmSurvivalServer")) {
    source(file.path(root_dir, "modules", "mod_km_survival.R"), local = FALSE)
  }

  lung <- survival::lung
  shiny::testServer(
    kmSurvivalServer,
    args = list(
      dataset = shiny::reactive(lung),
      current_theme = shiny::reactive("light")
    ),
    {
      session$setInputs(
        time_var = "time",
        event_var = "status",
        event_target = "2",
        strata_var = "None",
        time_interval = 200,
        run_analysis = 1
      )
      tbl <- surv_rates_df()
      expect_s3_class(tbl, "data.frame")
      expect_gt(nrow(tbl), 0L)
      expect_true(all(c("time", "n.risk", "surv", "ci") %in% names(tbl)))
      expect_false("strata" %in% names(tbl))

      expect_false(is.null(output$surv_rates))

      csv_path <- output$dl_tbl_surv_rates
      expect_true(file.exists(csv_path))
      dl_df <- utils::read.csv(csv_path, stringsAsFactors = FALSE)
      expect_equal(nrow(dl_df), nrow(tbl))
      expect_true(all(c("time", "n.risk", "surv", "ci") %in% names(dl_df)))
    }
  )
})

test_that("B23: freq_table preserves factor level order", {
  skip_if_not(requireNamespace("survival", quietly = TRUE))

  lung <- survival::lung
  ecog <- factor(
    lung$ph.ecog,
    levels = c(0, 1, 2, 3),
    labels = c("Fully active", "Restricted", "Ambulatory", "Limited")
  )
  tbl_na <- freq_table(ecog)
  expect_equal(
    tbl_na$Value,
    c("Fully active", "Restricted", "Ambulatory", "Limited", "(Missing)")
  )
  expect_equal(attr(tbl_na, "missing_n"), sum(is.na(ecog)))

  sex_fac <- factor(lung$sex, levels = c(1, 2), labels = c("Male", "Female"))
  tbl_sex <- freq_table(sex_fac)
  expect_equal(tbl_sex$Value, c("Male", "Female"))
})

test_that("weighted KM p-value and text use the matched-set clustered Cox model", {
  d <- data.frame(time = survival::lung$time, event = survival::lung$status - 1,
                  strata = factor(survival::lung$sex), weights = 1,
                  subclass = factor(rep_len(1:114, nrow(survival::lung))))
  # formula built in a function, as in the module: its environment has no `data`
  form <- local(as.formula("Surv(time, event) ~ strata"), envir = new.env(parent = globalenv()))
  if (!exists("km_compute_weighted_pval")) source(file.path(root, "modules", "mod_km_survival.R"))
  want <- summary(survival::coxph(survival::Surv(time, event) ~ strata, data = d,
                                  weights = weights, cluster = subclass))$waldtest[["pvalue"]]
  expect_equal(km_compute_weighted_pval(d, form), paste0("Weighted Cox p = ", format_pval(want)))
})
