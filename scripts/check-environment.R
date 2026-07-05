# Quick check: is the renv project library ready to launch? (a few seconds)
args <- commandArgs(trailingOnly = TRUE)
app_root <- if (length(args) >= 1) normalizePath(args[[1]], winslash = "/", mustWork = FALSE) else getwd()
setwd(app_root)

if (!file.exists("renv/activate.R")) {
  quit(save = "no", status = 1)
}

source("renv/activate.R")

critical <- c(
  "shiny", "shinydashboard", "shinycssloaders", "shinyWidgets",
  "shinyjs", "DT", "dplyr", "tidyr", "ggplot2", "survival", "broom"
)

missing <- critical[!vapply(critical, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) == 0) {
  quit(save = "no", status = 0)
}

quit(save = "no", status = 1)
