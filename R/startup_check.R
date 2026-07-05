# ============================================================================
# OncoDash R — Startup Health Check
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

#' Run startup checks: paths, R version, packages, module sourcing
run_startup_check <- function(app_root = detect_app_root()) {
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

  load_result <- load_oncodash_packages(
    tiers = c("critical", "clinical", "molecular"),
    allow_install = oncodash_allow_install()
  )
  tiers <- tier_status(load_result)

  module_dir <- file.path(app_root, "modules")
  if (checks$modules_dir) {
    module_files <- list.files(module_dir, pattern = "\\.R$", full.names = TRUE)
    for (f in module_files) {
      ok <- tryCatch({
        source(f, local = new.env(parent = globalenv()))
        TRUE
      }, error = function(e) {
        checks$failed_modules <<- c(checks$failed_modules, basename(f))
        FALSE
      })
      invisible(ok)
    }
  }

  install_cmds <- install_commands_for(load_result$missing)

  health <- c(checks, tiers, list(
    load_result = load_result,
    install_commands = install_cmds,
    launch_ok = tiers$critical_ok && checks$global_exists && checks$r_version_ok
  ))
  class(health) <- c("oncodash_health", "list")
  health
}

#' Blocking UI when critical packages missing
blocking_health_ui <- function(health) {
  missing <- health$critical_missing
  cmds <- health$install_commands
  fluidPage(
    tags$head(tags$title("OncoDash R — Startup Error")),
    div(
      style = "max-width:700px; margin:60px auto; font-family:Inter,sans-serif;",
      h2("OncoDash R cannot start"),
      p("Critical packages are missing. Install them and restart the app."),
      if (!health$r_version_ok) {
        p(style = "color:#ef4444;", "R version 4.1+ required. Current: ", health$r_version)
      },
      tags$ul(lapply(missing, function(m) tags$li(tags$code(m)))),
      if (length(cmds) > 0) {
        tagList(
          h4("Install commands"),
          tags$pre(paste(cmds, collapse = "\n"))
        )
      },
      p(tags$small("Set ONCODASH_ALLOW_INSTALL=true for development auto-install."))
    )
  )
}
