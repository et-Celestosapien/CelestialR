# OncoDash R — renv bootstrap (optional)
if (file.exists("renv/activate.R")) {
  source("renv/activate.R")
}

# App root for path-safe sourcing
if (!exists("ONCODASH_APP_ROOT", envir = .GlobalEnv)) {
  if (file.exists("global.R")) {
    assign("ONCODASH_APP_ROOT", normalizePath(getwd(), winslash = "/"), envir = .GlobalEnv)
  }
}
