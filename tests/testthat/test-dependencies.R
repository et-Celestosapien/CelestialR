library(testthat)

test_that("every tab name in app.R has an entry in CELESTIAL_TAB_PACKAGES", {
  root_dir <- if (exists("CELESTIAL_APP_ROOT", envir = .GlobalEnv)) {
    get("CELESTIAL_APP_ROOT", envir = .GlobalEnv)
  } else {
    detect_app_root()
  }
  app_path <- file.path(root_dir, "app.R")
  expect_true(file.exists(app_path))

  app_text <- paste(readLines(app_path, warn = FALSE), collapse = "\n")
  m <- gregexpr('tabName\\s*=\\s*"([^"]+)"', app_text, perl = TRUE)
  raw_matches <- regmatches(app_text, m)[[1]]
  app_tabs <- unique(sub('^tabName\\s*=\\s*"([^"]+)"$', "\\1", raw_matches, perl = TRUE))

  expect_gt(length(app_tabs), 0L)
  expect_true(all(app_tabs %in% names(CELESTIAL_TAB_PACKAGES)))
  expect_setequal(app_tabs, names(CELESTIAL_TAB_PACKAGES))
  expect_true(all(app_tabs %in% names(CELESTIAL_TAB_LABELS)))

  # Extra tab packages should not repeat core packages
  for (tab in names(CELESTIAL_TAB_PACKAGES)) {
    expect_equal(intersect(CELESTIAL_TAB_PACKAGES[[tab]], CELESTIAL_PACKAGES$core), character(0))
  }
})

test_that("core package list and namespace-only list are configured", {
  expected_core <- c(
    "shiny", "shinydashboard", "shinycssloaders", "shinyWidgets",
    "shinyjs", "DT", "dplyr", "tidyr", "ggplot2", "survival",
    "broom", "gt", "haven", "readxl"
  )
  expect_setequal(CELESTIAL_PACKAGES$core, expected_core)
  expect_true("rms" %in% CELESTIAL_NAMESPACE_ONLY)
})

test_that("PSM method extras map optimal/full and genetic methods", {
  expect_equal(psm_method_packages("nearest"), character(0))
  expect_equal(psm_method_packages("optimal"), "optmatch")
  expect_equal(psm_method_packages("full"), "optmatch")
  expect_setequal(psm_method_packages("genetic"), c("Matching", "rgenoud"))
})

test_that("resolve_missing_packages orders dependencies before dependents", {
  avail <- rbind(
    c(Package = "pkgA", Depends = NA, Imports = "pkgB, pkgC (>= 1.0)", LinkingTo = NA),
    c(Package = "pkgB", Depends = "R (>= 4.0.0), pkgD", Imports = NA, LinkingTo = "pkgE"),
    c(Package = "pkgC", Depends = NA, Imports = "pkgD, alreadyInstalled", LinkingTo = NA),
    c(Package = "pkgD", Depends = NA, Imports = "pkgF", LinkingTo = NA),
    c(Package = "pkgE", Depends = NA, Imports = NA, LinkingTo = NA),
    c(Package = "pkgF", Depends = NA, Imports = NA, LinkingTo = NA),
    c(Package = "alreadyInstalled", Depends = NA, Imports = NA, LinkingTo = NA)
  )
  rownames(avail) <- avail[, "Package"]

  ord <- resolve_missing_packages(
    pkgs = "pkgA",
    avail = avail,
    installed = c("alreadyInstalled"),
    base_pkgs = c("R", "base", "stats")
  )

  expect_setequal(ord, c("pkgA", "pkgB", "pkgC", "pkgD", "pkgE", "pkgF"))
  expect_equal(length(ord), length(unique(ord)))
  expect_false("alreadyInstalled" %in% ord)
  expect_false("R" %in% ord)

  # Dependencies must strictly precede dependents
  expect_lt(match("pkgF", ord), match("pkgD", ord))
  expect_lt(match("pkgD", ord), match("pkgB", ord))
  expect_lt(match("pkgE", ord), match("pkgB", ord))
  expect_lt(match("pkgD", ord), match("pkgC", ord))
  expect_lt(match("pkgB", ord), match("pkgA", ord))
  expect_lt(match("pkgC", ord), match("pkgA", ord))

  # Already-installed request returns empty vector
  expect_equal(
    resolve_missing_packages(
      pkgs = "alreadyInstalled",
      avail = avail,
      installed = c("alreadyInstalled"),
      base_pkgs = c("R", "base")
    ),
    character(0)
  )
})

test_that("resolve_missing_packages handles cyclic dependencies safely", {
  avail <- rbind(
    c(Package = "cyc1", Depends = NA, Imports = "cyc2", LinkingTo = NA),
    c(Package = "cyc2", Depends = NA, Imports = "cyc1", LinkingTo = NA)
  )
  rownames(avail) <- avail[, "Package"]

  ord <- resolve_missing_packages(
    pkgs = "cyc1",
    avail = avail,
    installed = character(0),
    base_pkgs = c("R", "base")
  )
  expect_setequal(ord, c("cyc1", "cyc2"))
})

test_that("celestial_cran_repos selects Posit Package Manager on Linux when codename is known", {
  tf_noble <- tempfile()
  tf_no_code <- tempfile()
  on.exit(unlink(c(tf_noble, tf_no_code), force = TRUE), add = TRUE)

  writeLines(c('NAME="Ubuntu"', 'VERSION_CODENAME="noble"'), tf_noble)
  writeLines(c('NAME="Custom Linux"', 'VERSION_ID="1.0"'), tf_no_code)

  expect_equal(
    unname(celestial_cran_repos(sysname = "Linux", os_release_path = tf_noble)),
    "https://packagemanager.posit.co/cran/__linux__/noble/latest"
  )
  expect_equal(
    unname(celestial_cran_repos(sysname = "Linux", os_release_path = tf_no_code)),
    "https://cloud.r-project.org"
  )
  expect_equal(
    unname(celestial_cran_repos(sysname = "Windows", os_release_path = tf_noble)),
    "https://cloud.r-project.org"
  )
  expect_equal(
    unname(celestial_cran_repos(sysname = "Darwin", os_release_path = tf_noble)),
    "https://cloud.r-project.org"
  )
})
