library(testthat)

root <- if (file.exists("global.R")) {
  normalizePath(getwd(), winslash = "/", mustWork = FALSE)
} else {
  normalizePath("..", winslash = "/", mustWork = FALSE)
}

source(file.path(root, "R", "dependencies.R"))
source(file.path(root, "R", "startup_check.R"))

if (!exists("pkg_available")) {
  pkg_available <- function(pkg) requireNamespace(pkg, quietly = TRUE)
}

# Some tests exercise shared helpers (safe_formula, apply_releveling,
# manuscript text generators) that live in global.R / R/*.R. Source the
# full app bootstrap so those are available, same as at runtime.
assign("CELESTIAL_APP_ROOT", root, envir = .GlobalEnv)
tryCatch(source(file.path(root, "global.R")), error = function(e) {
  message("[WARN] Could not source global.R for tests: ", conditionMessage(e))
})

test_dir(file.path(root, "tests", "testthat"), reporter = "summary")
