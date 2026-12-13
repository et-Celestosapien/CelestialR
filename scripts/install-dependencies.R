# Celestial R — install renv and package dependencies (CRAN / Posit Package Manager)
#
# Usage: Rscript install-dependencies.R <app_root> [core|missing|update|locked]
#   core            — install only core startup packages (analysis packages install on demand)
#   missing (default) — install all missing core + analysis packages
#   update          — refresh all packages to latest compatible versions
#   locked          — restore exact versions from renv.lock
args <- commandArgs(trailingOnly = TRUE)
app_root <- if (length(args) >= 1) normalizePath(args[[1]], winslash = "/", mustWork = FALSE) else getwd()
mode <- if (length(args) >= 2) tolower(args[[2]]) else "missing"
setwd(app_root)

Sys.setenv(CELESTIAL_ALLOW_INSTALL = "true")

message("=== Celestial R: dependency setup ===")
message("App root: ", app_root)
message("Install mode: ", mode)

if (getRversion() < "4.1.0") {
  stop("R 4.1.0 or newer is required. Current: ", R.version.string, call. = FALSE)
}

source(file.path("R", "dependencies.R"), local = FALSE)
celestial_configure_linux_user_agent()
repos <- celestial_cran_repos()
options(repos = repos)
message("Repository: ", unname(repos[["CRAN"]]))

if (!requireNamespace("renv", quietly = TRUE)) {
  message("Installing renv into user library...")
  install.packages("renv", repos = repos, quiet = TRUE)
}

if (!file.exists("renv/activate.R")) {
  message("Initializing renv project...")
  renv::init(bare = TRUE, restart = FALSE)
}

source("renv/activate.R")
# Re-apply binary repo after renv activation (Posit Package Manager on Linux)
celestial_configure_linux_user_agent()
options(repos = repos)

message("Project library: ", .libPaths()[1])
message("R ", R.version.string)

celestial_clear_install_locks()

core_pkgs <- CELESTIAL_PACKAGES$core
all_pkgs <- all_celestial_packages(include_psm_extras = FALSE)

if (identical(mode, "locked")) {
  if (!file.exists("renv.lock")) {
    stop("locked mode requires renv.lock. Run without -Locked first.", call. = FALSE)
  }
  message("Restoring pinned package versions from renv.lock...")
  renv::restore(prompt = FALSE)
  verify_pkgs <- core_pkgs
} else if (identical(mode, "core")) {
  installed <- rownames(installed.packages())
  needed <- setdiff(core_pkgs, installed)
  if (length(needed) == 0) {
    message("All core packages already present in project library.")
  } else {
    message("Installing ", length(needed), " missing core package(s)...")
    renv::install(needed, prompt = FALSE)
  }
  verify_pkgs <- core_pkgs
} else if (identical(mode, "update")) {
  message("Updating all packages to latest compatible versions...")
  if (file.exists("renv.lock") && length(rownames(installed.packages())) > 0L) {
    tryCatch(
      renv::update(packages = all_pkgs, prompt = FALSE),
      error = function(e) message("[WARN] renv::update: ", conditionMessage(e))
    )
  }
  renv::install(all_pkgs, prompt = FALSE)
  verify_pkgs <- all_pkgs
} else {
  installed <- rownames(installed.packages())
  needed <- setdiff(all_pkgs, installed)
  if (length(needed) == 0) {
    message("All required packages already present in project library.")
  } else {
    message("Installing ", length(needed), " missing package(s)...")
    renv::install(needed, prompt = FALSE)
  }
  verify_pkgs <- all_pkgs
}

message("Verifying installed packages...")
result <- load_celestial_packages(
  pkgs = verify_pkgs,
  allow_install = TRUE
)
core <- core_status(result)

message("")
message("Core: ", if (core$core_ok) "OK" else paste("MISSING:", paste(core$core_missing, collapse = ", ")))
if (!identical(mode, "core") && !identical(mode, "locked")) {
  extra_missing <- setdiff(result$missing, core_pkgs)
  message("Analysis extras: ", if (length(extra_missing) == 0) "OK" else paste("missing:", paste(extra_missing, collapse = ", ")))
}

if (length(result$missing) > 0) {
  message("")
  message("Remaining missing packages:")
  for (pkg in result$missing) message("  - ", pkg)
  message("")
  message("Manual install commands:")
  for (cmd in install_commands_for(result$missing)) message("  ", cmd)
}

if (!core$core_ok) {
  stop("Core packages are still missing. Resolve installs and retry.", call. = FALSE)
}

if (!"shiny" %in% rownames(installed.packages())) {
  stop(
    "Package 'shiny' is not in the project library after install (",
    .libPaths()[1], "). Close other R sessions and retry.",
    call. = FALSE
  )
}

message("")
message("Recording installed versions in renv.lock...")
tryCatch(
  renv::snapshot(prompt = FALSE),
  error = function(e) message("[WARN] renv snapshot failed: ", conditionMessage(e))
)

message("=== Dependency setup complete ===")
