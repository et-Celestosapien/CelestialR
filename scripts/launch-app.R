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

# A second launch must not die on "address already in use".
probe_host <- if (identical(host, "0.0.0.0")) "127.0.0.1" else host
port_busy <- function(p) {
  con <- tryCatch(suppressWarnings(socketConnection(probe_host, p, timeout = 1)),
                  error = function(e) NULL)
  if (is.null(con)) return(FALSE)
  close(con)
  TRUE
}

if (port_busy(port)) {
  url <- paste0("http://", probe_host, ":", port, "/")
  old_timeout <- options(timeout = 5)
  page <- tryCatch(suppressWarnings(readLines(url, warn = FALSE)),
                   error = function(e) "")
  options(old_timeout)
  if (any(grepl("<title>Celestial R</title>", page, fixed = TRUE))) {
    message("Celestial R is already running at ", url,
            "\nTo restart it (needed after an update), close its window first.")
    if (open_browser) utils::browseURL(url)
    quit(status = 0)
  }
  free <- Filter(function(p) !port_busy(p), port + 1:10)
  if (!length(free)) {
    stop("Ports ", port, " to ", port + 10, " are all in use.", call. = FALSE)
  }
  message("Port ", port, " is used by another program; using ", free[[1]], ".")
  port <- free[[1]]
}

message("Launching Celestial R at http://", host, ":", port, "/")
shiny::runApp(
  appDir = app_root,
  host = host,
  port = port,
  launch.browser = open_browser
)
