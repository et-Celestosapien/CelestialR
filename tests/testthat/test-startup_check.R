library(testthat)

test_that("detect_app_root returns a path", {
  root <- detect_app_root()
  expect_type(root, "character")
  expect_true(nzchar(root))
})

test_that("tier_status classifies packages", {
  load_result <- list(
    loaded = ONCODASH_PACKAGES$critical,
    missing = character(0),
    status = setNames(rep(TRUE, length(ONCODASH_PACKAGES$critical)), ONCODASH_PACKAGES$critical)
  )
  ts <- tier_status(load_result)
  expect_true(ts$critical_ok)
})

test_that("install_commands_for generates CRAN command", {
  cmds <- install_commands_for(c("ggplot2"))
  expect_match(cmds[1], "install.packages")
})

test_that("blocking launch when critical missing", {
  skip_if_not(requireNamespace("shiny", quietly = TRUE))
  health <- list(
    critical_ok = FALSE,
    critical_missing = "shiny",
    r_version_ok = TRUE,
    install_commands = "install.packages('shiny')"
  )
  ui <- blocking_health_ui(health)
  expect_true(inherits(ui, "shiny.tag") || inherits(ui, "shiny.tag.list"))
})
