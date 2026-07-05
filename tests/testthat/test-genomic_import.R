library(testthat)

test_that("validate_maf_df detects missing columns", {
  skip_if_not(exists("validate_maf_df"), "genomic helpers not loaded")
  bad <- data.frame(Hugo_Symbol = "TP53")
  res <- validate_maf_df(bad)
  expect_false(res$ok)
})

test_that("validate_maf_df passes fixture", {
  skip_if_not(exists("validate_maf_df"), "genomic helpers not loaded")
  maf_path <- testthat::test_path("..", "fixtures", "sample.maf")
  skip_if_not(file.exists(maf_path), "MAF fixture missing")
  df <- read.delim(maf_path, stringsAsFactors = FALSE)
  res <- validate_maf_df(df)
  expect_true(res$ok)
})

test_that("read_expression_matrix loads fixture", {
  skip_if_not(exists("read_expression_matrix"), "genomic helpers not loaded")
  expr_path <- testthat::test_path("..", "fixtures", "expression_matrix.tsv")
  skip_if_not(file.exists(expr_path), "expression fixture missing")
  mat <- read_expression_matrix(expr_path)
  expect_true(is.matrix(mat))
  expect_equal(ncol(mat), 5)
})

test_that("align_sample_ids finds overlap", {
  skip_if_not(exists("align_sample_ids"), "genomic helpers not loaded")
  expr_path <- testthat::test_path("..", "fixtures", "expression_matrix.tsv")
  clin_path <- testthat::test_path("..", "fixtures", "clinical.csv")
  skip_if_not(all(file.exists(c(expr_path, clin_path))), "fixtures missing")
  mat <- read_expression_matrix(expr_path)
  clin <- read.csv(clin_path, stringsAsFactors = FALSE)
  al <- align_sample_ids(mat, clin, "sample_id")
  expect_true(al$ok)
  expect_equal(al$n_overlap, 5)
})
