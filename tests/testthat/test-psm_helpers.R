library(testthat)

test_that("safe_formula backtick-quotes terms and preserves caller environment", {
  form <- safe_formula("Surv(time, event)", c("age", "tumor size"))
  expect_s3_class(form, "formula")
  expect_equal(deparse(form), "Surv(time, event) ~ age + `tumor size`")

  local_var <- 42
  form2 <- (function() safe_formula("y", "x"))()
  expect_false(identical(environment(form2), globalenv()))
})

test_that("safe_formula's environment resolves caller-local objects for weighted models", {
  skip_if_not(pkg_available("survival"))
  df <- data.frame(
    time = stats::rexp(60, 0.1), event = stats::rbinom(60, 1, 0.7),
    age = stats::rnorm(60, 60, 10), weights = stats::runif(60, 0.5, 2)
  )
  fit_via_reactive <- (function() {
    df_sub <- df
    form <- safe_formula("Surv(time, event)", "age")
    survival::coxph(form, data = df_sub, weights = df_sub$weights, robust = TRUE)
  })()
  expect_s3_class(fit_via_reactive, "coxph")
})

test_that("apply_releveling only touches factor/character columns and relevels on request", {
  df <- data.frame(grp = factor(c("B", "A", "C", "A")), x = 1:4, stringsAsFactors = FALSE)
  out <- apply_releveling(df, "grp", list())
  expect_equal(levels(out$grp), c("A", "B", "C"))

  out2 <- apply_releveling(df, "grp", list(ref_grp = "C"))
  expect_equal(levels(out2$grp)[1], "C")

  out3 <- apply_releveling(df, "x", list())
  expect_equal(out3$x, df$x)
})

test_that("psm_manuscript produces prose describing the matching result", {
  match_summary <- list(n_treated_before = 100, n_control_before = 50,
                        n_treated_after = 40, n_control_after = 40)
  txt <- psm_manuscript(
    match_summary = match_summary,
    bal_before = c(0.5, 0.3), bal_after = c(0.05, 0.02),
    method = "nearest", ratio = 1,
    treatment_var = "treat_group", covariates = c("age", "stage")
  )
  expect_type(txt, "character")
  expect_match(txt, "100 treated")
  expect_match(txt, "nearest-neighbor")
  expect_match(txt, "adequate covariate balance")
})

test_that("psm_manuscript returns empty string when there is no match result", {
  expect_equal(psm_manuscript(NULL, NULL, NULL, "nearest", 1, "treat", "age"), "")
})

test_that("MatchIt + cobalt integration produces a matched cohort with weights", {
  skip_if_not(pkg_available("MatchIt"))
  skip_if_not(pkg_available("cobalt"))
  set.seed(42)
  n <- 200
  df <- data.frame(
    age = round(rnorm(n, 60, 10)),
    stage = factor(sample(c("I", "II", "III"), n, replace = TRUE))
  )
  df$treat <- rbinom(n, 1, plogis(-1 + 0.02 * df$age))
  form <- safe_formula("treat", c("age", "stage"))
  m <- MatchIt::matchit(form, data = df, method = "nearest", distance = "glm")
  md <- MatchIt::match.data(m)

  expect_true("weights" %in% names(md))
  expect_true(nrow(md) <= nrow(df))

  bt <- cobalt::bal.tab(m, un = TRUE, binary = "std")
  expect_true("Balance" %in% names(bt))
  expect_true(all(c("Diff.Un", "Diff.Adj") %in% names(bt$Balance)))
})
