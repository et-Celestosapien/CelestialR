# ============================================================================
# Celestial R — Core + On-Demand Package Dependencies
# ============================================================================

#' Core packages required to launch the app (installed/attached at startup)
CELESTIAL_CORE_PACKAGES <- c(
  "shiny", "shinydashboard", "shinycssloaders", "shinyWidgets",
  "shinyjs", "DT", "dplyr", "tidyr", "ggplot2", "survival",
  "broom", "gt", "haven", "readxl"
)

#' Map every sidebar tab name to the extra (non-core) packages its module uses.
#' Core-only tabs map to character(0).
CELESTIAL_TAB_PACKAGES <- list(
  tab_import       = character(0),
  tab_editor       = character(0),
  tab_transform    = character(0),
  tab_descriptive  = c("moments", "nortest", "car"),
  tab_crosstabs    = c("DescTools"),
  tab_compare      = c("car", "effectsize", "rstatix"),
  tab_correlation  = c("corrplot", "GGally"),
  tab_logistic     = c("gtsummary", "broom.helpers", "patchwork", "pROC", "car"),
  tab_km           = c("survminer", "ggrepel"),
  tab_cox          = c("gtsummary", "broom.helpers", "survminer", "patchwork", "car"),
  tab_ph           = c("survminer", "patchwork"),
  tab_competing    = c("tidycmprsk", "ggsurvfit"),
  tab_landmark     = c("survminer"),
  tab_rmst         = c("survRM2", "survminer"),
  tab_subgroup     = c("patchwork"),
  tab_nomogram     = c("rms", "gtsummary", "broom.helpers", "pROC"),
  tab_psm          = c("MatchIt", "cobalt", "gtsummary", "broom.helpers", "survminer"),
  tab_study_design = c("gtsummary"),
  tab_power        = c("pwr"),
  tab_dose_tox     = c("gtsummary", "broom.helpers", "pROC"),
  tab_ae_summary   = character(0),
  tab_response     = character(0),
  tab_health       = character(0),
  tab_export       = c("writexl", "officer", "flextable")
)

#' Extra packages required only when running specific PSM matching methods
CELESTIAL_PSM_METHOD_PACKAGES <- list(
  nearest = character(0),
  optimal = c("optmatch"),
  full    = c("optmatch"),
  genetic = c("Matching", "rgenoud")
)

#' Human-readable analysis labels for each sidebar tab
CELESTIAL_TAB_LABELS <- c(
  tab_import       = "Import & Preview",
  tab_editor       = "Data Editor",
  tab_transform    = "Transform",
  tab_descriptive  = "Descriptives",
  tab_crosstabs    = "Cross-Tabs",
  tab_compare      = "Compare Means",
  tab_correlation  = "Correlation",
  tab_logistic     = "Logistic Regression",
  tab_km           = "Kaplan-Meier Curves",
  tab_cox          = "Cox Regression",
  tab_ph           = "PH Assumption",
  tab_competing    = "Competing Risks",
  tab_landmark     = "Landmark Analysis",
  tab_rmst         = "RMST",
  tab_subgroup     = "Subgroup Analysis",
  tab_nomogram     = "Nomogram",
  tab_psm          = "Propensity Score Matching",
  tab_study_design = "CONSORT & Arm Balance",
  tab_power        = "Sample Size / Power",
  tab_dose_tox     = "Dose-Toxicity Correlation",
  tab_ae_summary   = "AE Summary (CTCAE)",
  tab_response     = "Response Plots",
  tab_health       = "System Status",
  tab_export       = "Export"
)

#' Structured package manifest (core + per-tab extras)
CELESTIAL_PACKAGES <- list(
  core = CELESTIAL_CORE_PACKAGES,
  tabs = CELESTIAL_TAB_PACKAGES
)

#' Packages that must be namespace-loaded only, never attached to the
#' search path: they export functions that collide with core Shiny/tidyverse
#' names (e.g. rms::validate masks shiny::validate, used unqualified
#' throughout the app). All app code calls into these packages via `::`.
CELESTIAL_NAMESPACE_ONLY <- c("rms")

#' Extra packages required by a given tab
tab_packages <- function(tab_name) {
  if (is.null(tab_name) || !nzchar(tab_name)) return(character(0))
  pkgs <- CELESTIAL_TAB_PACKAGES[[tab_name]]
  if (is.null(pkgs)) character(0) else pkgs
}

#' Human-readable label for a given tab
tab_label <- function(tab_name) {
  if (is.null(tab_name) || !nzchar(tab_name)) return("")
  if (tab_name %in% names(CELESTIAL_TAB_LABELS)) {
    unname(CELESTIAL_TAB_LABELS[[tab_name]])
  } else {
    tab_name
  }
}

#' Extra packages required for a PSM matching method
psm_method_packages <- function(method) {
  if (is.null(method) || !nzchar(method)) return(character(0))
  pkgs <- CELESTIAL_PSM_METHOD_PACKAGES[[method]]
  if (is.null(pkgs)) character(0) else pkgs
}

#' Unique vector of all non-core packages across tabs (and optionally PSM methods)
all_extra_packages <- function(include_psm_extras = FALSE) {
  pkgs <- unlist(CELESTIAL_TAB_PACKAGES, use.names = FALSE)
  if (isTRUE(include_psm_extras)) {
    pkgs <- c(pkgs, unlist(CELESTIAL_PSM_METHOD_PACKAGES, use.names = FALSE))
  }
  setdiff(unique(pkgs), CELESTIAL_CORE_PACKAGES)
}

#' Unique vector of all known packages (core + optional)
all_celestial_packages <- function(include_psm_extras = FALSE) {
  unique(c(CELESTIAL_CORE_PACKAGES, all_extra_packages(include_psm_extras = include_psm_extras)))
}

#' Check if automatic core install at startup is allowed
celestial_allow_install <- function() {
  identical(tolower(Sys.getenv("CELESTIAL_ALLOW_INSTALL", "false")), "true")
}

#' Check if renv project library is active
celestial_renv_active <- function() {
  nzchar(Sys.getenv("RENV_PROJECT", unset = ""))
}

#' Parse Linux distribution codename from /etc/os-release
celestial_linux_codename <- function(os_release_path = "/etc/os-release") {
  if (is.null(os_release_path) || !file.exists(os_release_path)) {
    return(NULL)
  }
  lines <- tryCatch(readLines(os_release_path, warn = FALSE), error = function(e) character(0))
  if (length(lines) == 0L) return(NULL)

  extract_key <- function(key) {
    pat <- paste0("^", key, "=")
    hits <- grep(pat, lines, value = TRUE)
    if (length(hits) == 0L) return(NULL)
    val <- sub(pat, "", hits[1L])
    val <- trimws(val)
    val <- gsub('^["\']|["\']$', "", val)
    val <- tolower(trimws(val))
    if (nzchar(val) && grepl("^[a-z0-9_-]+$", val)) val else NULL
  }

  codename <- extract_key("VERSION_CODENAME")
  if (is.null(codename)) {
    codename <- extract_key("UBUNTU_CODENAME")
  }
  codename
}

#' Resolve package repository (Posit Package Manager binaries on Linux when
#' codename is known, otherwise CRAN)
celestial_cran_repos <- function(sysname = Sys.info()[["sysname"]],
                                os_release_path = "/etc/os-release") {
  if (identical(sysname, "Linux")) {
    codename <- celestial_linux_codename(os_release_path)
    if (!is.null(codename) && nzchar(codename)) {
      return(c(CRAN = paste0("https://packagemanager.posit.co/cran/__linux__/", codename, "/latest")))
    }
  }
  c(CRAN = "https://cloud.r-project.org")
}

#' Ensure HTTPUserAgent identifies the R version on Linux so Posit Package
#' Manager serves precompiled binary packages instead of source tarballs
celestial_configure_linux_user_agent <- function(sysname = Sys.info()[["sysname"]]) {
  if (!identical(sysname, "Linux")) return(invisible(NULL))
  ua <- getOption("HTTPUserAgent")
  if (is.null(ua) || !grepl("R \\(", ua)) {
    options(HTTPUserAgent = sprintf(
      "R/%s R (%s)",
      getRversion(),
      paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"])
    ))
  }
  invisible(getOption("HTTPUserAgent"))
}

#' Test whether a library directory is writable
.celestial_dir_writable <- function(path) {
  if (is.null(path) || !nzchar(path) || !dir.exists(path)) return(FALSE)
  probe <- file.path(path, paste0(".celestial_write_probe_", Sys.getpid(), "_", sample.int(1e6, 1L)))
  ok <- tryCatch({
    created <- suppressWarnings(file.create(probe))
    if (isTRUE(created)) {
      unlink(probe, force = TRUE)
      TRUE
    } else {
      FALSE
    }
  }, error = function(e) FALSE)
  isTRUE(ok)
}

#' Return the active writable library (.libPaths()[1]); create and prepend
#' a user library if the active library is not writable
celestial_target_library <- function() {
  active_lib <- .libPaths()[1L]
  if (.celestial_dir_writable(active_lib)) {
    return(active_lib)
  }

  user_lib <- Sys.getenv("R_LIBS_USER", unset = "")
  if (nzchar(user_lib)) {
    user_lib <- strsplit(user_lib, .Platform$path.sep, fixed = TRUE)[[1L]][1L]
  } else {
    r_minor <- sub("\\..*$", "", R.version$minor)
    user_lib <- file.path(
      path.expand("~"), "R",
      paste0(R.version$platform, "-library"),
      paste0(R.version$major, ".", r_minor)
    )
  }

  if (!dir.exists(user_lib)) {
    dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
  }
  if (dir.exists(user_lib) && .celestial_dir_writable(user_lib)) {
    .libPaths(c(user_lib, .libPaths()))
    return(.libPaths()[1L])
  }

  active_lib
}

#' Remove stale R package install locks (common on Windows)
celestial_clear_install_locks <- function(libs = .libPaths()) {
  for (lib in unique(libs)) {
    if (is.null(lib) || !dir.exists(lib)) next
    locks <- list.files(lib, pattern = "^00LOCK($|-)", full.names = TRUE)
    for (lockdir in locks) {
      if (dir.exists(lockdir)) {
        message("Removing stale install lock: ", lockdir)
        tryCatch(unlink(lockdir, recursive = TRUE, force = TRUE), error = function(e) NULL)
      }
    }
  }
}

#' Safely fetch available.packages() matrix; returns NULL when offline/unreachable
fetch_available_packages <- function(repos = celestial_cran_repos()) {
  celestial_configure_linux_user_agent()
  avail <- tryCatch(
    suppressWarnings(utils::available.packages(repos = repos)),
    error = function(e) NULL
  )
  if (is.null(avail) || !is.matrix(avail) || nrow(avail) == 0L) {
    return(NULL)
  }
  avail
}

#' Resolve missing packages and their recursive Depends/Imports/LinkingTo
#' dependencies, ordered strictly with dependencies before dependents.
resolve_missing_packages <- function(pkgs,
                                     avail = NULL,
                                     installed = NULL,
                                     base_pkgs = NULL) {
  pkgs <- unique(as.character(pkgs))
  pkgs <- pkgs[!is.na(pkgs) & nzchar(pkgs)]
  if (length(pkgs) == 0L) return(character(0))

  if (is.null(installed)) {
    installed <- rownames(utils::installed.packages())
  }
  if (is.null(base_pkgs)) {
    base_pkgs <- c("R", rownames(utils::installed.packages(priority = "base")))
  } else {
    base_pkgs <- unique(c("R", base_pkgs))
  }
  already <- unique(c(installed, base_pkgs))

  direct_missing <- setdiff(pkgs, already)
  if (length(direct_missing) == 0L) {
    return(character(0))
  }

  if (is.null(avail)) {
    avail <- fetch_available_packages()
  }
  if (is.null(avail) || !is.matrix(avail) || nrow(avail) == 0L) {
    attr(direct_missing, "offline") <- TRUE
    return(direct_missing)
  }

  if (!"Package" %in% colnames(avail) && !is.null(rownames(avail))) {
    avail <- cbind(Package = rownames(avail), avail)
  }

  dep_types <- intersect(c("Depends", "Imports", "LinkingTo"), colnames(avail))
  if (length(dep_types) == 0L) {
    return(direct_missing)
  }

  all_deps_map <- tools::package_dependencies(
    packages = direct_missing,
    db = avail,
    which = dep_types,
    recursive = TRUE
  )
  all_needed <- unique(c(direct_missing, unlist(all_deps_map, use.names = FALSE)))
  all_needed <- all_needed[!is.na(all_needed) & nzchar(all_needed)]
  missing_set <- setdiff(all_needed, already)

  if (length(missing_set) <= 1L) {
    return(missing_set)
  }

  direct_deps <- tools::package_dependencies(
    packages = missing_set,
    db = avail,
    which = dep_types,
    recursive = FALSE
  )

  ordered <- character(0)
  visited <- character(0)
  visiting <- character(0)

  visit <- function(p) {
    if (p %in% visited || p %in% visiting) return(invisible(NULL))
    visiting <<- c(visiting, p)
    deps <- direct_deps[[p]]
    if (!is.null(deps) && length(deps) > 0L) {
      deps <- intersect(deps, missing_set)
      for (d in deps) {
        visit(d)
      }
    }
    visiting <<- setdiff(visiting, p)
    visited <<- c(visited, p)
    ordered <<- c(ordered, p)
  }

  for (p in missing_set) {
    visit(p)
  }

  ordered
}

#' Install a single package into the target library using platform binary repos
install_celestial_package <- function(pkg,
                                     lib = celestial_target_library(),
                                     repos = celestial_cran_repos(),
                                     dependencies = NA) {
  celestial_configure_linux_user_agent()
  celestial_clear_install_locks(unique(c(lib, .libPaths())))

  run_install <- function() {
    tryCatch({
      suppressWarnings(
        utils::install.packages(
          pkgs = pkg,
          lib = lib,
          repos = repos,
          dependencies = dependencies,
          quiet = TRUE
        )
      )
      TRUE
    }, error = function(e) {
      message("  [WARN] Failed to install '", pkg, "': ", conditionMessage(e))
      FALSE
    })
  }

  run_install()
  if (!requireNamespace(pkg, quietly = TRUE)) {
    celestial_clear_install_locks(unique(c(lib, .libPaths())))
    run_install()
  }

  isTRUE(requireNamespace(pkg, quietly = TRUE))
}

#' Attach packages with library(), never attaching CELESTIAL_NAMESPACE_ONLY packages
attach_celestial_packages <- function(pkgs) {
  pkgs <- unique(as.character(pkgs))
  pkgs <- pkgs[!is.na(pkgs) & nzchar(pkgs)]
  if (length(pkgs) == 0L) return(logical(0))

  status <- stats::setNames(rep(FALSE, length(pkgs)), pkgs)
  for (pkg in pkgs) {
    status[[pkg]] <- tryCatch({
      if (pkg %in% CELESTIAL_NAMESPACE_ONLY) {
        isTRUE(requireNamespace(pkg, quietly = TRUE))
      } else {
        if (!paste0("package:", pkg) %in% search()) {
          suppressPackageStartupMessages(
            library(pkg, character.only = TRUE, quietly = TRUE)
          )
        }
        paste0("package:", pkg) %in% search()
      }
    }, error = function(e) {
      message("  [WARN] Could not load '", pkg, "': ", conditionMessage(e))
      FALSE
    })
  }
  status
}

#' Load core (or specified) packages; optionally install missing when allowed
load_celestial_packages <- function(pkgs = CELESTIAL_CORE_PACKAGES,
                                   allow_install = celestial_allow_install()) {
  pkgs <- unique(as.character(pkgs))
  pkgs <- pkgs[!is.na(pkgs) & nzchar(pkgs)]
  status <- stats::setNames(rep(FALSE, length(pkgs)), pkgs)

  if (length(pkgs) > 0L && isTRUE(allow_install)) {
    missing_now <- pkgs[!vapply(pkgs, requireNamespace, logical(1L), quietly = TRUE)]
    if (length(missing_now) > 0L) {
      target_lib <- celestial_target_library()
      repos <- celestial_cran_repos()
      install_order <- resolve_missing_packages(missing_now)
      for (pkg in install_order) {
        message("Celestial: Installing ", pkg, "...")
        install_celestial_package(
          pkg,
          lib = target_lib,
          repos = repos,
          dependencies = if (isTRUE(attr(install_order, "offline"))) NA else FALSE
        )
      }
    }
  }

  if (length(pkgs) > 0L) {
    status <- attach_celestial_packages(pkgs)
  }

  list(
    loaded = names(status)[status],
    missing = names(status)[!status],
    status = status
  )
}

#' Generate install commands for missing packages
install_commands_for <- function(missing_pkgs) {
  missing_pkgs <- unique(missing_pkgs)
  if (length(missing_pkgs) == 0L) return(character(0))
  paste0("install.packages(c('", paste(missing_pkgs, collapse = "','"), "'))")
}

#' Check core package availability from a load_celestial_packages() result
core_status <- function(load_result) {
  core_ok <- all(CELESTIAL_CORE_PACKAGES %in% load_result$loaded)
  list(
    core_ok = core_ok,
    core_missing = setdiff(CELESTIAL_CORE_PACKAGES, load_result$loaded)
  )
}

#' Check whether all extra packages for a tab are installed
tab_packages_status <- function(tab_name, installed = NULL) {
  req_pkgs <- tab_packages(tab_name)
  if (length(req_pkgs) == 0L) {
    return(list(required = character(0), installed = character(0),
                missing = character(0), ready = TRUE))
  }
  if (is.null(installed)) {
    is_inst <- vapply(req_pkgs, requireNamespace, logical(1L), quietly = TRUE)
  } else {
    is_inst <- req_pkgs %in% installed
  }
  list(
    required = req_pkgs,
    installed = req_pkgs[is_inst],
    missing = req_pkgs[!is_inst],
    ready = all(is_inst)
  )
}

#' Guard a Shiny reactive/output when on-demand packages are not yet installed.
#' Subscribes to session$userData$pkg_version (if present) so outputs refresh
#' automatically after the user confirms installation.
require_packages_ui <- function(pkgs, session = shiny::getDefaultReactiveDomain()) {
  if (!is.null(session) && !is.null(session$userData) &&
      !is.null(session$userData$pkg_version)) {
    session$userData$pkg_version()
  }
  pkgs <- unique(as.character(pkgs))
  pkgs <- pkgs[!is.na(pkgs) & nzchar(pkgs)]
  if (length(pkgs) == 0L) return(invisible(TRUE))

  installed <- vapply(pkgs, requireNamespace, logical(1L), quietly = TRUE)
  missing <- pkgs[!installed]
  if (length(missing) > 0L) {
    shiny::validate(shiny::need(
      FALSE,
      paste0(
        "Required package(s) not installed: ",
        paste(missing, collapse = ", "),
        ". Confirm installation when opening this tab to enable this analysis."
      )
    ))
  }

  # Ensure installed packages are attached (or namespace-loaded for rms)
  to_attach <- setdiff(pkgs, CELESTIAL_NAMESPACE_ONLY)
  not_attached <- to_attach[!paste0("package:", to_attach) %in% search()]
  if (length(not_attached) > 0L) {
    attach_celestial_packages(not_attached)
  }
  invisible(TRUE)
}
