# ============================================================================
# OncoDash R — Genomic Data Helpers
# ============================================================================

MAF_REQUIRED_COLS <- c(
  "Hugo_Symbol", "Variant_Classification", "Tumor_Sample_Barcode"
)

#' Validate MAF data frame columns
validate_maf_df <- function(df) {
  missing <- setdiff(MAF_REQUIRED_COLS, names(df))
  if (length(missing) > 0) {
    return(list(ok = FALSE, message = paste("Missing MAF columns:", paste(missing, collapse = ", "))))
  }
  list(ok = TRUE, message = "OK")
}

#' Read MAF file into data.frame
read_maf_file <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (ext %in% c("gz", "maf", "txt", "tsv", "csv")) {
    if (grepl("\\.gz$", path, ignore.case = TRUE)) {
      con <- gzfile(path, open = "rt")
      on.exit(close(con))
      df <- read.delim(con, stringsAsFactors = FALSE, check.names = FALSE)
    } else if (ext == "csv") {
      df <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
    } else {
      df <- read.delim(path, stringsAsFactors = FALSE, check.names = FALSE)
    }
  } else {
    stop("Unsupported MAF format: ", ext)
  }
  df
}

#' Create maftools MAF object if package available
create_maf_object <- function(df, clinical = NULL) {
  if (!pkg_available("maftools")) {
    stop("maftools is required for MAF objects.")
  }
  if (!is.null(clinical) && nrow(clinical) > 0) {
    maftools::read.maf(maf = df, clinicalData = clinical, verbose = FALSE)
  } else {
    maftools::read.maf(maf = df, verbose = FALSE)
  }
}

#' Read expression matrix (genes x samples)
read_expression_matrix <- function(path) {
  ext <- tolower(tools::file_ext(path))
  df <- if (ext == "csv") {
    read.csv(path, row.names = 1, check.names = FALSE)
  } else {
    read.delim(path, row.names = 1, check.names = FALSE)
  }
  as.matrix(df)
}

#' Read GMT gene set file
read_gmt_file <- function(path) {
  lines <- readLines(path, warn = FALSE)
  sets <- lapply(lines, function(l) {
    parts <- strsplit(l, "\t")[[1]]
    if (length(parts) < 3) return(NULL)
    list(name = parts[1], genes = parts[-(1:2)])
  })
  sets <- Filter(Negate(is.null), sets)
  stats::setNames(lapply(sets, `[[`, "genes"), vapply(sets, `[[`, "", "name"))
}

#' Align sample IDs between expression and clinical
align_sample_ids <- function(expr, clinical, sample_col) {
  if (is.null(expr) || is.null(clinical)) {
    return(list(ok = FALSE, message = "Expression or clinical data missing."))
  }
  expr_samples <- trimws(colnames(expr))
  clin_samples <- trimws(as.character(clinical[[sample_col]]))
  overlap <- intersect(expr_samples, clin_samples)
  if (length(overlap) == 0) {
    return(list(ok = FALSE, message = "No overlapping sample IDs between expression and clinical."))
  }
  list(
    ok = TRUE,
    overlap = overlap,
    n_expr = length(expr_samples),
    n_clin = length(clin_samples),
    n_overlap = length(overlap)
  )
}

#' Top variable genes from expression matrix
top_variable_genes <- function(expr, n = 50) {
  if (is.null(expr) || nrow(expr) == 0) return(character(0))
  v <- apply(expr, 1, stats::var, na.rm = TRUE)
  names(sort(v, decreasing = TRUE))[seq_len(min(n, length(v)))]
}

#' Row-scale expression matrix
scale_expression <- function(expr, method = "row_zscore") {
  if (method == "none") return(expr)
  if (method == "log2") return(log2(expr + 1))
  if (method == "row_zscore") {
    t(scale(t(expr)))
  } else {
    expr
  }
}
