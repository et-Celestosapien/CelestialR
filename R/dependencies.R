# ============================================================================
# OncoDash R — Tiered Package Dependencies
# ============================================================================

#' Package tiers: critical (block launch), clinical (disable tabs)
ONCODASH_PACKAGES <- list(
  critical = c(
    "shiny", "shinydashboard", "shinycssloaders", "shinyWidgets",
    "shinyjs", "DT", "dplyr", "tidyr", "ggplot2", "survival", "broom"
  ),
  clinical = c(
    "haven", "readxl", "writexl", "forcats", "stringr", "lubridate",
    "gtsummary", "broom.helpers", "gt", "ggrepel", "patchwork", "corrplot", "GGally",
    "survminer", "car", "nortest", "moments", "DescTools", "effectsize",
    "rstatix", "cmprsk", "survRM2", "tidycmprsk", "ggsurvfit", "pROC",
    "officer", "flextable", "MatchIt", "cobalt", "pwr", "rms"
  )
)

#' Map sidebar tabs to required package tiers
ONCODASH_TAB_REQUIREMENTS <- list(
  tab_import       = "critical",
  tab_transform    = "critical",
  tab_descriptive  = "critical",
  tab_crosstabs    = "critical",
  tab_compare      = "critical",
  tab_correlation  = "critical",
  tab_logistic     = "critical",
  tab_km           = "clinical",
  tab_cox          = "clinical",
  tab_ph           = "clinical",
  tab_competing    = "clinical",
  tab_landmark     = "clinical",
  tab_rmst         = "clinical",
  tab_subgroup     = "clinical",
  tab_nomogram     = "clinical",
  tab_psm          = "clinical",
  tab_study_design = "clinical",
  tab_power        = "clinical",
  tab_dose_tox     = "clinical",
  tab_ae_summary   = "critical",
  tab_response     = "critical",
  tab_health       = "critical",
  tab_export       = "critical"
)

#' Check if install is allowed (development mode)
oncodash_allow_install <- function() {
  identical(tolower(Sys.getenv("ONCODASH_ALLOW_INSTALL", "false")), "true")
}

#' Check if renv project library is active
oncodash_renv_active <- function() {
  nzchar(Sys.getenv("RENV_PROJECT", unset = ""))
}

#' Remove stale R package install locks (common on Windows)
oncodash_clear_install_locks <- function() {
  for (lib in .libPaths()) {
    lockdir <- file.path(lib, "00LOCK")
    if (dir.exists(lockdir)) {
      message("Removing stale install lock: ", lockdir)
      tryCatch(unlink(lockdir, recursive = TRUE, force = TRUE), error = function(e) NULL)
    }
  }
}

#' Install a single package (CRAN) into the active library
install_oncodash_package <- function(pkg) {
  oncodash_clear_install_locks()
  cran_repos <- c(CRAN = "https://cloud.r-project.org")

  installer <- function() {
    if (oncodash_renv_active()) {
      renv::install(pkg, prompt = FALSE)
    } else {
      install.packages(pkg, dependencies = TRUE, quiet = TRUE, repos = cran_repos)
    }
  }

  ok <- tryCatch({
    installer()
    TRUE
  }, error = function(e) {
    message("  [WARN] Failed to install '", pkg, "': ", conditionMessage(e))
    FALSE
  })

  if (!ok) {
    oncodash_clear_install_locks()
    tryCatch(installer(), error = function(e) {
      message("  [WARN] Retry failed for '", pkg, "': ", conditionMessage(e))
    })
  }

  pkg %in% rownames(installed.packages())
}

#' Packages that must be namespace-loaded only, never attached to the
#' search path: they export functions that collide with core Shiny/tidyverse
#' names (e.g. rms::validate masks shiny::validate, used unqualified
#' throughout the app). All app code calls into these packages via `::`.
ONCODASH_NAMESPACE_ONLY <- c("rms")

#' Load packages for a tier; optionally install missing in dev mode
load_oncodash_packages <- function(tiers = c("critical", "clinical"),
                                   allow_install = oncodash_allow_install()) {
  pkgs <- unique(unlist(ONCODASH_PACKAGES[tiers]))
  status <- setNames(rep(FALSE, length(pkgs)), pkgs)

  for (pkg in pkgs) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      if (allow_install) {
        message("OncoDash: Installing ", pkg, "...")
        tryCatch(install_oncodash_package(pkg), error = function(e) {
          message("  [WARN] Failed to install '", pkg, "': ", e$message)
        })
      }
    }
    status[[pkg]] <- tryCatch({
      if (pkg %in% ONCODASH_NAMESPACE_ONLY) {
        requireNamespace(pkg, quietly = TRUE)
      } else {
        suppressPackageStartupMessages(
          require(pkg, character.only = TRUE, quietly = TRUE)
        )
      }
    }, error = function(e) FALSE)
  }

  list(
    loaded = names(status)[status],
    missing = names(status)[!status],
    status = status
  )
}

#' Generate install commands for missing packages
install_commands_for <- function(missing_pkgs) {
  if (length(missing_pkgs) == 0) return(character(0))
  paste0("install.packages(c('", paste(missing_pkgs, collapse = "','"), "'))")
}

#' Check tier availability
tier_status <- function(load_result) {
  critical_ok <- all(ONCODASH_PACKAGES$critical %in% load_result$loaded)
  clinical_ok <- all(ONCODASH_PACKAGES$clinical %in% load_result$loaded)
  list(
    critical_ok = critical_ok,
    clinical_ok = clinical_ok,
    critical_missing = setdiff(ONCODASH_PACKAGES$critical, load_result$loaded),
    clinical_missing = setdiff(ONCODASH_PACKAGES$clinical, load_result$loaded)
  )
}

#' Tab availability given load result
tab_available <- function(tab_name, load_result) {
  req_tier <- ONCODASH_TAB_REQUIREMENTS[[tab_name]]
  if (is.null(req_tier)) return(TRUE)
  tier <- tier_status(load_result)
  if (req_tier == "critical") return(tier$critical_ok)
  if (req_tier == "clinical") return(tier$critical_ok && tier$clinical_ok)
  TRUE
}
