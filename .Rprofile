# Celestial R — renv bootstrap (optional)
if (file.exists("renv/activate.R")) {
  source("renv/activate.R")
}

# App root for path-safe sourcing
if (!exists("CELESTIAL_APP_ROOT", envir = .GlobalEnv)) {
  if (file.exists("global.R")) {
    assign("CELESTIAL_APP_ROOT", normalizePath(getwd(), winslash = "/"), envir = .GlobalEnv)
  }
}
