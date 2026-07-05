# OncoDash R — install renv and all package tiers (CRAN + Bioconductor)
#
# Usage: Rscript install-dependencies.R <app_root> [missing|update|locked]
#   missing (default) — install only what is not in the project library
#   update          — refresh all packages to latest compatible versions
#   locked          — restore exact versions from renv.lock
args <- commandArgs(trailingOnly = TRUE)
app_root <- if (length(args) >= 1) normalizePath(args[[1]], winslash = "/", mustWork = FALSE) else getwd()
mode <- if (length(args) >= 2) tolower(args[[2]]) else "missing"
setwd(app_root)

Sys.setenv(ONCODASH_ALLOW_INSTALL = "true")

message("=== OncoDash R: dependency setup ===")
message("App root: ", app_root)
message("Install mode: ", mode)

cran <- "https://cloud.r-project.org"

if (getRversion() < "4.1.0") {
  stop("R 4.1.0 or newer is required. Current: ", R.version.string, call. = FALSE)
}

if (!requireNamespace("renv", quietly = TRUE)) {
  message("Installing renv into user library...")
  install.packages("renv", repos = cran, quiet = TRUE)
}

if (!file.exists("renv/activate.R")) {
  message("Initializing renv project...")
  renv::init(bare = TRUE, restart = FALSE)
}

source("renv/activate.R")
bioc_ver <- if (requireNamespace("BiocManager", quietly = TRUE)) BiocManager::version() else "n/a"
message("Project library: ", .libPaths()[1])
message("R ", R.version.string, " / Bioconductor ", bioc_ver)

if (!requireNamespace("BiocManager", quietly = TRUE)) {
  message("Installing BiocManager into project library...")
  renv::install("BiocManager", prompt = FALSE)
}
options(repos = BiocManager::repositories())

source(file.path("R", "dependencies.R"), local = FALSE)
oncodash_clear_install_locks()

all_pkgs <- unique(unlist(ONCODASH_PACKAGES[c("critical", "clinical", "molecular")]))

if (identical(mode, "locked")) {
  if (!file.exists("renv.lock")) {
    stop("locked mode requires renv.lock. Run without -Locked first.", call. = FALSE)
  }
  message("Restoring pinned package versions from renv.lock...")
  renv::restore(prompt = FALSE)
} else if (identical(mode, "update")) {
  message("Updating all packages to latest compatible versions...")
  if (file.exists("renv.lock") && length(rownames(installed.packages())) > 0L) {
    tryCatch(
      renv::update(packages = all_pkgs, prompt = FALSE),
      error = function(e) message("[WARN] renv::update: ", conditionMessage(e))
    )
  }
  renv::install(all_pkgs, prompt = FALSE)
} else {
  installed <- rownames(installed.packages())
  needed <- setdiff(all_pkgs, installed)
  if (length(needed) == 0) {
    message("All required packages already present in project library.")
  } else {
    message("Installing ", length(needed), " missing package(s)...")
    renv::install(needed, prompt = FALSE)
  }
}

message("Verifying tiers and installing any remaining packages...")
result <- load_oncodash_packages(
  tiers = c("critical", "clinical", "molecular"),
  allow_install = TRUE
)
tiers <- tier_status(result)

message("")
message("Critical:  ", if (tiers$critical_ok) "OK" else paste("MISSING:", paste(tiers$critical_missing, collapse = ", ")))
message("Clinical:  ", if (tiers$clinical_ok) "OK" else paste("missing:", paste(tiers$clinical_missing, collapse = ", ")))
message("Molecular: ", if (tiers$molecular_ok) "OK" else paste("missing:", paste(tiers$molecular_missing, collapse = ", ")))

if (length(result$missing) > 0) {
  message("")
  message("Remaining missing packages:")
  for (pkg in result$missing) message("  - ", pkg)
  message("")
  message("Manual install commands:")
  for (cmd in install_commands_for(result$missing)) message("  ", cmd)
}

if (!tiers$critical_ok) {
  stop("Critical packages are still missing. Resolve installs and retry.", call. = FALSE)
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
