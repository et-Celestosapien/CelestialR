library(testthat)

test_that("detect_app_root returns a path", {
  root <- detect_app_root()
  expect_type(root, "character")
  expect_true(nzchar(root))
})

test_that("core_status classifies core packages", {
  load_result <- list(
    loaded = CELESTIAL_PACKAGES$core,
    missing = character(0),
    status = setNames(rep(TRUE, length(CELESTIAL_PACKAGES$core)), CELESTIAL_PACKAGES$core)
  )
  cs <- core_status(load_result)
  expect_true(cs$core_ok)
  expect_equal(cs$core_missing, character(0))

  partial <- list(
    loaded = setdiff(CELESTIAL_PACKAGES$core, "gt"),
    missing = "gt",
    status = setNames(CELESTIAL_PACKAGES$core != "gt", CELESTIAL_PACKAGES$core)
  )
  cs2 <- core_status(partial)
  expect_false(cs2$core_ok)
  expect_equal(cs2$core_missing, "gt")
})

test_that("install_commands_for generates CRAN command", {
  cmds <- install_commands_for(c("ggplot2"))
  expect_match(cmds[1], "install.packages")
})

test_that("blocking launch when core packages missing", {
  skip_if_not(requireNamespace("shiny", quietly = TRUE))
  health <- list(
    core_ok = FALSE,
    core_missing = "shiny",
    r_version_ok = TRUE,
    install_commands = "install.packages('shiny')"
  )
  ui <- blocking_health_ui(health)
  expect_true(inherits(ui, "shiny.tag") || inherits(ui, "shiny.tag.list"))
})
