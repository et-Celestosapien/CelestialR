library(testthat)

root <- if (file.exists("global.R")) {
  normalizePath(getwd(), winslash = "/", mustWork = FALSE)
} else {
  normalizePath("..", winslash = "/", mustWork = FALSE)
}

source(file.path(root, "R", "dependencies.R"))
source(file.path(root, "R", "startup_check.R"))
source(file.path(root, "R", "genomic_helpers.R"))

if (!exists("pkg_available")) {
  pkg_available <- function(pkg) requireNamespace(pkg, quietly = TRUE)
}

test_dir(file.path(root, "tests", "testthat"), reporter = "summary")
