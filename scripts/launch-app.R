# Celestial R — launch Shiny app from PowerShell launcher
args <- commandArgs(trailingOnly = TRUE)
app_root <- normalizePath(if (length(args) >= 1) args[[1]] else ".", winslash = "/", mustWork = FALSE)
host <- if (length(args) >= 2) args[[2]] else "127.0.0.1"
port <- as.integer(if (length(args) >= 3) args[[3]] else 3838L)
open_browser <- if (length(args) >= 4) !identical(toupper(args[[4]]), "FALSE") else TRUE

setwd(app_root)
if (file.exists("renv/activate.R")) {
  source("renv/activate.R")
}

Sys.setenv(CELESTIAL_ALLOW_INSTALL = "false")

if (!requireNamespace("shiny", quietly = TRUE)) {
  stop(
    "Package 'shiny' is not installed in the project library (",
    .libPaths()[1], "). Run Launch-CelestialR.ps1 without -SkipInstall.",
    call. = FALSE
  )
}

message("Launching Celestial R at http://", host, ":", port, "/")
shiny::runApp(
  appDir = app_root,
  host = host,
  port = port,
  launch.browser = open_browser
)
