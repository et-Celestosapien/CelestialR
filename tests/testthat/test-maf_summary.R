library(testthat)

test_that("TMB smoke test with maftools", {
  skip_if_not(pkg_available("maftools"), "maftools not installed")
  maf_path <- testthat::test_path("..", "fixtures", "sample.maf")
  skip_if_not(file.exists(maf_path), "MAF fixture missing")
  df <- read.delim(maf_path, stringsAsFactors = FALSE)
  maf <- maftools::read.maf(maf = df, verbose = FALSE)
  tmb <- maftools::tmb(maf = maf, captureSize = 50, logScale = FALSE)
  expect_true(nrow(tmb) >= 1)
  expect_true("total_perMB" %in% names(tmb))
})

test_that("Cox model runs on synthetic survival data", {
  skip_if_not(requireNamespace("survival", quietly = TRUE))
  set.seed(42)
  n <- 50
  df <- data.frame(
    time = rexp(n, 0.05),
    event = rbinom(n, 1, 0.6),
    group = factor(sample(c("A", "B"), n, replace = TRUE))
  )
  fit <- survival::coxph(survival::Surv(time, event) ~ group, data = df)
  expect_s3_class(fit, "coxph")
})
