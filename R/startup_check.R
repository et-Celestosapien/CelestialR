# ============================================================================
# Celestial R — Startup Health Check
# ============================================================================

#' Detect application root directory
detect_app_root <- function() {
  if (file.exists("global.R")) {
    return(normalizePath(getwd(), winslash = "/", mustWork = FALSE))
  }
  ofile <- sys.frame(1)$ofile
  if (!is.null(ofile)) {
    return(normalizePath(dirname(ofile), winslash = "/", mustWork = FALSE))
  }
  normalizePath(".", winslash = "/", mustWork = FALSE)
}

#' Run startup checks: paths, R version, core packages, single-pass module sourcing
run_startup_check <- function(app_root = detect_app_root(),
                              load_result = NULL,
                              source_modules = TRUE,
                              module_env = globalenv()) {
  app_root <- normalizePath(app_root, winslash = "/", mustWork = FALSE)

  checks <- list(
    app_root = app_root,
    global_exists = file.exists(file.path(app_root, "global.R")),
    modules_dir = file.exists(file.path(app_root, "modules")),
    www_dir = file.exists(file.path(app_root, "www")),
    r_version = R.version.string,
    r_version_ok = getRversion() >= "4.1.0",
    renv_active = requireNamespace("renv", quietly = TRUE) &&
      file.exists(file.path(app_root, "renv.lock")),
    failed_modules = character(0)
  )

  if (is.null(load_result)) {
    load_result <- load_celestial_packages(
      pkgs = CELESTIAL_PACKAGES$core,
      allow_install = celestial_allow_install()
    )
  }
  core <- core_status(load_result)
  launch_ok <- core$core_ok && checks$global_exists && checks$r_version_ok

  module_dir <- file.path(app_root, "modules")
  if (launch_ok && checks$modules_dir && isTRUE(source_modules)) {
    module_files <- sort(list.files(module_dir, pattern = "\\.R$", full.names = TRUE))
    source_local <- if (identical(module_env, globalenv())) FALSE else module_env
    for (f in module_files) {
      ok <- tryCatch({
        source(f, local = source_local)
        TRUE
      }, error = function(e) {
        message("Warning: Could not source module '", basename(f), "': ", e$message)
        checks$failed_modules <<- c(checks$failed_modules, basename(f))
        FALSE
      })
      invisible(ok)
    }
  }

  install_cmds <- install_commands_for(core$core_missing)

  health <- c(checks, core, list(
    load_result = load_result,
    install_commands = install_cmds,
    launch_ok = launch_ok
  ))
  class(health) <- c("celestial_health", "list")
  health
}

#' Blocking UI when core packages are missing
blocking_health_ui <- function(health) {
  missing <- health$core_missing
  cmds <- health$install_commands
  shiny::fluidPage(
    shiny::tags$head(shiny::tags$title("Celestial R — Startup Error")),
    shiny::div(
      style = "max-width:700px; margin:60px auto; font-family:Inter,sans-serif;",
      shiny::h2("Celestial R cannot start"),
      shiny::p("Core packages are missing. Install them and restart the app."),
      if (!health$r_version_ok) {
        shiny::p(style = "color:#ef4444;", "R version 4.1+ required. Current: ", health$r_version)
      },
      shiny::tags$ul(lapply(missing, function(m) shiny::tags$li(shiny::tags$code(m)))),
      if (length(cmds) > 0) {
        shiny::tagList(
          shiny::h4("Install commands"),
          shiny::tags$pre(paste(cmds, collapse = "\n"))
        )
      },
      shiny::p(shiny::tags$small("Set CELESTIAL_ALLOW_INSTALL=true to auto-install missing core packages at startup."))
    )
  )
}
