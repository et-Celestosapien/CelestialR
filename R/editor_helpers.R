# ============================================================================
# SPSS-Style Data Editor — Pure Helper Functions
# ============================================================================
# Pure functions for managing a data.frame with SPSS metadata:
#   - haven_labelled / haven_labelled_spss columns
#   - variable labels (attr(col, "label"))
#   - value labels (attr(col, "labels"))
#   - user-missing values & ranges (attr(col, "na_values"), attr(col, "na_range"))
#   - SPSS display formats (attr(col, "format.spss"))
# ============================================================================

SPSS_RESERVED_WORDS <- c(
  "ALL", "AND", "BY", "EQ", "GE", "GT", "LE", "LT", "NE", "NOT", "OR", "TO", "WITH"
)

# ---------------------------
# Internal low-level helpers
# ---------------------------

#' Extract bare underlying vector without attributes (converting factors/POSIXt)
.bare_values <- function(x) {
  if (is.factor(x)) return(as.character(x))
  if (inherits(x, "POSIXt")) return(as.Date(x))
  if (inherits(x, "Date")) {
    d <- unclass(x)
    attributes(d) <- NULL
    return(as.Date(d, origin = "1970-01-01"))
  }
  v <- unclass(x)
  attributes(v) <- NULL
  v
}

#' Strictly parse a single date string (YYYY-MM-DD or YYYY/MM/DD)
.parse_date_scalar <- function(s) {
  if (inherits(s, "Date")) return(s[1L])
  if (inherits(s, "POSIXt")) return(as.Date(s[1L]))
  if (!is.character(s) || length(s) != 1L || is.na(s)) return(as.Date(NA))
  s <- trimws(s)
  if (!nzchar(s)) return(as.Date(NA))
  if (grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", s)) {
    return(suppressWarnings(as.Date(s, format = "%Y-%m-%d")))
  }
  if (grepl("^\\d{4}/\\d{1,2}/\\d{1,2}$", s)) {
    return(suppressWarnings(as.Date(s, format = "%Y/%m/%d")))
  }
  as.Date(NA)
}

#' Strictly parse a character vector to Date (vectorized)
.parse_date_vec <- function(x) {
  n <- length(x)
  out <- as.Date(rep(NA_real_, n), origin = "1970-01-01")
  if (n == 0L) return(out)
  s <- trimws(as.character(x))
  is_dash <- !is.na(s) & grepl("^\\d{4}-\\d{1,2}-\\d{1,2}$", s)
  if (any(is_dash)) {
    out[is_dash] <- suppressWarnings(as.Date(s[is_dash], format = "%Y-%m-%d"))
  }
  is_slash <- !is.na(s) & grepl("^\\d{4}/\\d{1,2}/\\d{1,2}$", s)
  if (any(is_slash)) {
    out[is_slash] <- suppressWarnings(as.Date(s[is_slash], format = "%Y/%m/%d"))
  }
  out
}

#' Normalize an SPSS variable type label
.normalize_spss_type <- function(type) {
  if (is.null(type) || length(type) != 1L || is.na(type)) {
    stop("Variable type must be Numeric, String, or Date.", call. = FALSE)
  }
  key <- tolower(trimws(as.character(type)))
  switch(key,
    "numeric"   = "Numeric",
    "string"    = "String",
    "character" = "String",
    "date"      = "Date",
    stop("Variable type must be Numeric, String, or Date (got '", type, "').", call. = FALSE)
  )
}

#' Construct a column with SPSS metadata (haven_labelled / labelled_spss / plain)
.build_spss_column <- function(raw, type, label = NULL, labels = NULL,
                               na_values = NULL, na_range = NULL,
                               format_spss = NULL) {
  type <- .normalize_spss_type(type)

  if (is.null(label) || length(label) == 0L || is.na(label[1L]) || !nzchar(label[1L])) {
    label <- NULL
  } else {
    label <- as.character(label[1L])
  }

  if (is.null(labels) || length(labels) == 0L) labels <- NULL
  if (is.null(na_values) || length(na_values) == 0L) na_values <- NULL
  if (is.null(na_range) || length(na_range) == 0L) na_range <- NULL
  if (is.null(format_spss) || length(format_spss) == 0L ||
      is.na(format_spss[1L]) || !nzchar(format_spss[1L])) {
    format_spss <- NULL
  } else {
    format_spss <- as.character(format_spss[1L])
  }

  if (identical(type, "Date")) {
    res <- if (inherits(raw, "Date")) {
      d <- unclass(raw)
      attributes(d) <- NULL
      as.Date(d, origin = "1970-01-01")
    } else {
      as.Date(raw, origin = "1970-01-01")
    }
    if (!is.null(label)) attr(res, "label") <- label
    if (!is.null(format_spss)) attr(res, "format.spss") <- format_spss
    return(res)
  }

  if (identical(type, "Numeric")) {
    raw_num <- as.numeric(raw)
    if (!is.null(labels)) {
      labels <- stats::setNames(as.numeric(unname(labels)), names(labels))
    }
    if (!is.null(na_values)) {
      na_values <- as.numeric(na_values)
    }
    if (!is.null(na_range)) {
      na_range <- as.numeric(na_range)
    }

    if (!is.null(na_values) || !is.null(na_range)) {
      res <- haven::labelled_spss(
        raw_num,
        labels = labels,
        na_values = na_values,
        na_range = na_range,
        label = label
      )
    } else if (!is.null(labels)) {
      res <- haven::labelled(raw_num, labels = labels, label = label)
    } else {
      res <- raw_num
      if (!is.null(label)) attr(res, "label") <- label
    }
    if (!is.null(format_spss)) attr(res, "format.spss") <- format_spss
    return(res)
  }

  # String
  raw_chr <- as.character(raw)
  if (!is.null(labels)) {
    labels <- stats::setNames(as.character(unname(labels)), names(labels))
  }
  if (!is.null(na_values)) {
    na_values <- as.character(na_values)
  }

  # Drop incompatible or too-narrow string format.spss so haven::write_sav never fails
  if (!is.null(format_spss)) {
    if (!grepl("^A[0-9]+$", format_spss, ignore.case = TRUE)) {
      format_spss <- NULL
    } else {
      fmt_w <- suppressWarnings(as.integer(sub("^A", "", format_spss, ignore.case = TRUE)))
      non_na <- raw_chr[!is.na(raw_chr)]
      max_b <- if (length(non_na) > 0L) max(nchar(non_na, type = "bytes")) else 0L
      if (is.na(fmt_w) || max_b > fmt_w) {
        format_spss <- NULL
      }
    }
  }

  if (!is.null(na_values)) {
    res <- haven::labelled_spss(
      raw_chr,
      labels = labels,
      na_values = na_values,
      na_range = NULL,
      label = label
    )
  } else if (!is.null(labels)) {
    res <- haven::labelled(raw_chr, labels = labels, label = label)
  } else {
    res <- raw_chr
    if (!is.null(label)) attr(res, "label") <- label
  }
  if (!is.null(format_spss)) attr(res, "format.spss") <- format_spss
  res
}

#' Subset rows while preserving all column metadata (label, format.spss, haven_labelled)
.subset_rows_preserve <- function(df, idx) {
  cols <- lapply(df, function(x) {
    lbl <- attr(x, "label", exact = TRUE)
    fmt <- attr(x, "format.spss")
    res <- x[idx]
    if (!is.null(lbl)) attr(res, "label") <- lbl
    if (!is.null(fmt)) attr(res, "format.spss") <- fmt
    res
  })
  n_out <- if (length(cols) > 0L) {
    length(cols[[1L]])
  } else {
    length(seq_len(nrow(df))[idx])
  }
  structure(cols, class = "data.frame", row.names = .set_row_names(n_out))
}

# ---------------------------
# 1. Analysis View Conversion
# ---------------------------

#' Convert a metadata-rich data.frame into a plain analysis-ready data.frame
#'
#' - User-missing values (na_values) and ranges (na_range) become NA.
#' - Value-labelled columns become factors using label names, keeping any
#'   unlabelled non-missing values as their own levels.
#' - Labelled numeric columns without value labels stay plain numeric.
#' - Dates stay Date.
as_analysis <- function(df) {
  if (is.null(df)) return(NULL)
  if (!is.data.frame(df)) {
    stop("Expected a data.frame.", call. = FALSE)
  }
  if (ncol(df) == 0L) {
    return(structure(list(), class = "data.frame",
                     row.names = .set_row_names(nrow(df))))
  }

  cols <- lapply(df, function(x) {
    if (inherits(x, "Date")) {
      d <- unclass(x)
      attributes(d) <- NULL
      return(as.Date(d, origin = "1970-01-01"))
    }
    if (inherits(x, "POSIXct")) {
      tz <- attr(x, "tzone")
      v <- unclass(x)
      attributes(v) <- NULL
      return(as.POSIXct(v, origin = "1970-01-01", tz = if (is.null(tz)) "" else tz))
    }
    if (inherits(x, "POSIXlt")) {
      return(as.POSIXct(x))
    }
    if (is.factor(x)) {
      return(factor(as.character(x), levels = levels(x), ordered = is.ordered(x)))
    }

    if (haven::is.labelled(x)) {
      raw <- unclass(x)
      is_num <- is.numeric(raw)
      attributes(raw) <- NULL

      vals <- attr(x, "labels")
      na_vals <- attr(x, "na_values")
      na_rng <- attr(x, "na_range")

      # Normalize tagged NAs (e.g. from Stata) to plain NA
      if (anyNA(raw)) {
        raw[is.na(raw)] <- if (is_num) NA_real_ else NA_character_
      }

      # Convert discrete user-missing values to NA
      if (!is.null(na_vals) && length(na_vals) > 0L) {
        if (is_num) {
          na_num <- as.numeric(na_vals)
          raw[!is.na(raw) & raw %in% na_num] <- NA_real_
        } else {
          na_chr <- as.character(na_vals)
          raw[!is.na(raw) & raw %in% na_chr] <- NA_character_
        }
      }

      # Convert user-missing range to NA (numeric only)
      if (is_num && !is.null(na_rng) && length(na_rng) == 2L) {
        lo <- min(as.numeric(na_rng))
        hi <- max(as.numeric(na_rng))
        raw[!is.na(raw) & raw >= lo & raw <= hi] <- NA_real_
      }

      # Filter out value labels that belong to user-missing codes or NA
      if (!is.null(vals) && length(vals) > 0L) {
        keep_lbl <- !is.na(vals)
        if (!is.null(na_vals) && length(na_vals) > 0L) {
          if (is_num) {
            keep_lbl <- keep_lbl & !(as.numeric(vals) %in% as.numeric(na_vals))
          } else {
            keep_lbl <- keep_lbl & !(as.character(vals) %in% as.character(na_vals))
          }
        }
        if (is_num && !is.null(na_rng) && length(na_rng) == 2L) {
          lo <- min(as.numeric(na_rng))
          hi <- max(as.numeric(na_rng))
          keep_lbl <- keep_lbl & !(as.numeric(vals) >= lo & as.numeric(vals) <= hi)
        }
        vals <- vals[keep_lbl]
      }

      # No active value labels -> return plain numeric or character
      if (is.null(vals) || length(vals) == 0L) {
        return(if (is_num) as.numeric(raw) else as.character(raw))
      }

      # Value-labelled -> factor with labels, keeping unlabelled values as levels
      if (is_num) {
        v_codes <- as.numeric(unname(vals))
        idx <- match(as.numeric(raw), v_codes)
      } else {
        v_codes <- as.character(unname(vals))
        idx <- match(as.character(raw), v_codes)
      }

      mapped <- rep(NA_character_, length(raw))
      hit <- !is.na(idx)
      if (any(hit)) {
        mapped[hit] <- names(vals)[idx[hit]]
      }
      unlabelled <- is.na(idx) & !is.na(raw)
      if (any(unlabelled)) {
        mapped[unlabelled] <- as.character(raw[unlabelled])
      }

      unlabelled_vals <- unique(raw[unlabelled])
      if (length(unlabelled_vals) > 0L) {
        unlabelled_vals <- sort(unlabelled_vals)
      }
      lvls <- unique(c(names(vals), as.character(unlabelled_vals)))
      return(factor(mapped, levels = lvls))
    }

    # Plain columns: strip any SPSS metadata attributes
    if (is.integer(x)) return(as.integer(x))
    if (is.numeric(x)) return(as.numeric(x))
    if (is.character(x)) return(as.character(x))
    if (is.logical(x)) return(as.logical(x))
    x
  })

  structure(cols, class = "data.frame", row.names = .set_row_names(nrow(df)))
}

# ---------------------------
# 2. Variable Metadata Inspection
# ---------------------------

#' Classify a column into SPSS Variable View type: Numeric, String, or Date
spss_var_type <- function(x) {
  if (inherits(x, "Date") || inherits(x, "POSIXt")) return("Date")
  if (is.factor(x) || is.character(x) || is.logical(x)) return("String")
  if (is.numeric(unclass(x))) return("Numeric")
  "String"
}

#' Extract SPSS decimal places for a column
spss_var_decimals <- function(x) {
  if (!identical(spss_var_type(x), "Numeric")) return(0L)
  fmt <- attr(x, "format.spss")
  if (!is.null(fmt) && is.character(fmt) && length(fmt) == 1L && nzchar(fmt)) {
    if (grepl("\\.([0-9]+)$", fmt)) {
      dec <- suppressWarnings(as.integer(sub("^.*\\.([0-9]+)$", "\\1", fmt)))
      if (!is.na(dec)) return(dec)
    }
    if (grepl("^[A-Za-z]+[0-9]+$", fmt)) {
      return(0L)
    }
  }
  if (is.integer(unclass(x))) return(0L)
  2L
}

#' Format value labels as "1=Male; 2=Female"
format_value_labels <- function(labels) {
  if (haven::is.labelled(labels)) {
    labels <- attr(labels, "labels")
  }
  if (is.null(labels) || length(labels) == 0L) return("")
  valid <- !is.na(labels)
  labels <- labels[valid]
  if (length(labels) == 0L) return("")
  nms <- names(labels)
  if (is.null(nms)) nms <- rep("", length(labels))
  paste(paste0(as.character(unname(labels)), "=", nms), collapse = "; ")
}

#' Parse value labels string "1=Male; 2=Female" into a named vector
parse_value_labels <- function(text, type = "Numeric") {
  type <- .normalize_spss_type(type)
  if (is.null(text) || length(text) == 0L || is.na(text[1L])) return(NULL)
  s <- trimws(as.character(text[1L]))
  if (!nzchar(s)) return(NULL)

  if (identical(type, "Date")) {
    stop("Value labels are not supported for Date variables.", call. = FALSE)
  }

  parts <- trimws(strsplit(s, ";", fixed = TRUE)[[1L]])
  parts <- parts[nzchar(parts)]
  if (length(parts) == 0L) return(NULL)

  codes_chr <- character(length(parts))
  lbls_chr <- character(length(parts))

  for (i in seq_along(parts)) {
    p <- parts[i]
    eq_pos <- regexpr("=", p, fixed = TRUE)[1L]
    if (eq_pos <= 0L) {
      stop("Invalid value label '", p, "'. Expected 'code=Label' (e.g. 1=Male; 2=Female).",
           call. = FALSE)
    }
    c_str <- trimws(substr(p, 1L, eq_pos - 1L))
    l_str <- trimws(substr(p, eq_pos + 1L, nchar(p)))
    if (!nzchar(c_str) || !nzchar(l_str)) {
      stop("Both code and label are required in '", p, "'.", call. = FALSE)
    }
    codes_chr[i] <- c_str
    lbls_chr[i] <- l_str
  }

  if (identical(type, "Numeric")) {
    codes <- suppressWarnings(as.numeric(codes_chr))
    bad <- is.na(codes) | !is.finite(codes)
    if (any(bad)) {
      stop("Numeric variable requires numeric value label codes (invalid: '",
           codes_chr[which(bad)[1L]], "').", call. = FALSE)
    }
  } else {
    codes <- codes_chr
  }

  if (anyDuplicated(codes) > 0L) {
    dup <- codes[anyDuplicated(codes)]
    stop("Duplicate value label code: '", dup, "'.", call. = FALSE)
  }

  stats::setNames(codes, lbls_chr)
}

#' Format user-missing values and range as "9, 99" or "90 thru 99" or "90 thru 99, -1"
format_missing_values <- function(na_values = NULL, na_range = NULL) {
  if (inherits(na_values, "haven_labelled_spss") && is.null(na_range)) {
    na_range <- attr(na_values, "na_range")
    na_values <- attr(na_values, "na_values")
  } else if (haven::is.labelled(na_values) && is.null(na_range)) {
    na_range <- attr(na_values, "na_range")
    na_values <- attr(na_values, "na_values")
  }

  parts <- character(0)
  if (!is.null(na_range) && length(na_range) == 2L) {
    fmt_bound <- function(b) {
      if (is.infinite(b) && b < 0) "LO"
      else if (is.infinite(b) && b > 0) "HI"
      else as.character(b)
    }
    parts <- c(parts, paste(fmt_bound(na_range[1L]), "thru", fmt_bound(na_range[2L])))
  }
  if (!is.null(na_values) && length(na_values) > 0L) {
    parts <- c(parts, as.character(na_values))
  }
  if (length(parts) == 0L) return("")
  paste(parts, collapse = ", ")
}

#' Parse missing values string ("9, 99" up to 3 discrete, or "90 thru 99" + optional 1 value)
parse_missing_values <- function(text, type = "Numeric") {
  type <- .normalize_spss_type(type)
  if (is.null(text) || length(text) == 0L || is.na(text[1L])) {
    return(list(na_values = NULL, na_range = NULL))
  }
  s <- trimws(as.character(text[1L]))
  if (!nzchar(s)) {
    return(list(na_values = NULL, na_range = NULL))
  }

  if (identical(type, "Date")) {
    stop("User-missing values are not supported for Date variables.", call. = FALSE)
  }

  parts <- trimws(strsplit(s, ",", fixed = TRUE)[[1L]])
  if (any(!nzchar(parts))) {
    stop("Invalid missing values: empty entry between commas.", call. = FALSE)
  }

  is_range <- grepl("\\bthru\\b", parts, ignore.case = TRUE, perl = TRUE)
  range_parts <- parts[is_range]
  disc_parts <- parts[!is_range]

  if (length(range_parts) > 1L) {
    stop("At most one missing value range ('lo thru hi') is allowed.", call. = FALSE)
  }

  na_range <- NULL
  if (length(range_parts) == 1L) {
    if (!identical(type, "Numeric")) {
      stop("Missing value ranges ('thru') are only supported for Numeric variables.",
           call. = FALSE)
    }
    bounds <- trimws(strsplit(range_parts[1L], "(?i)\\s+thru\\s+", perl = TRUE)[[1L]])
    if (length(bounds) != 2L || any(!nzchar(bounds))) {
      stop("Invalid missing range '", range_parts[1L],
           "'. Expected 'lo thru hi' (e.g. 90 thru 99).", call. = FALSE)
    }
    parse_bound <- function(tok) {
      u <- toupper(tok)
      if (u %in% c("LO", "LOWEST")) return(-Inf)
      if (u %in% c("HI", "HIGHEST")) return(Inf)
      suppressWarnings(as.numeric(tok))
    }
    lo <- parse_bound(bounds[1L])
    hi <- parse_bound(bounds[2L])
    if (is.na(lo) || is.na(hi)) {
      stop("Invalid numeric bounds in missing range '", range_parts[1L], "'.",
           call. = FALSE)
    }
    if (lo > hi) {
      stop("Missing range lower bound (", lo, ") must be <= upper bound (", hi, ").",
           call. = FALSE)
    }
    na_range <- c(lo, hi)
  }

  na_values <- NULL
  if (length(disc_parts) > 0L) {
    if (identical(type, "Numeric")) {
      vals <- suppressWarnings(as.numeric(disc_parts))
      bad <- is.na(vals) | !is.finite(vals)
      if (any(bad)) {
        stop("Invalid numeric missing value '", disc_parts[which(bad)[1L]], "'.",
             call. = FALSE)
      }
      na_values <- unique(vals)
    } else {
      na_values <- unique(disc_parts)
    }
  }

  if (!is.null(na_range)) {
    if (!is.null(na_values) && length(na_values) > 1L) {
      stop("With a missing range, SPSS allows at most 1 additional discrete missing value.",
           call. = FALSE)
    }
  } else {
    if (!is.null(na_values) && length(na_values) > 3L) {
      stop("SPSS allows at most 3 discrete missing values.", call. = FALSE)
    }
  }

  list(na_values = na_values, na_range = na_range)
}

#' Build SPSS Variable View table for a data.frame
variable_table <- function(df) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0L) {
    return(data.frame(
      Name = character(0),
      Type = character(0),
      Label = character(0),
      Values = character(0),
      Missing = character(0),
      Decimals = integer(0),
      stringsAsFactors = FALSE
    ))
  }

  nms <- names(df)
  types <- vapply(df, spss_var_type, character(1L), USE.NAMES = FALSE)
  labels <- vapply(df, function(x) {
    lbl <- attr(x, "label", exact = TRUE)
    if (is.null(lbl) || length(lbl) == 0L || is.na(lbl[1L])) "" else as.character(lbl[1L])
  }, character(1L), USE.NAMES = FALSE)
  val_lbls <- vapply(df, function(x) {
    format_value_labels(attr(x, "labels"))
  }, character(1L), USE.NAMES = FALSE)
  miss_str <- vapply(df, function(x) {
    format_missing_values(attr(x, "na_values"), attr(x, "na_range"))
  }, character(1L), USE.NAMES = FALSE)
  decs <- vapply(df, spss_var_decimals, integer(1L), USE.NAMES = FALSE)

  data.frame(
    Name = nms,
    Type = types,
    Label = labels,
    Values = val_lbls,
    Missing = miss_str,
    Decimals = decs,
    stringsAsFactors = FALSE
  )
}

# ---------------------------
# 3. SPSS Variable Name Validation
# ---------------------------

#' Validate an SPSS variable name and return list(valid = logical, reason = character)
validate_spss_name <- function(name, existing_names = character(0), current_name = NULL) {
  if (is.null(name) || !is.character(name) || length(name) != 1L || is.na(name)) {
    return(list(valid = FALSE, reason = "Variable name must be a non-empty string."))
  }
  if (!nzchar(name)) {
    return(list(valid = FALSE, reason = "Variable name cannot be empty."))
  }
  if (nchar(name, type = "bytes") > 64L || nchar(name) > 64L) {
    return(list(valid = FALSE, reason = "Variable name must be at most 64 characters."))
  }
  if (!grepl("^[A-Za-z@]", name)) {
    return(list(valid = FALSE, reason = "Variable name must start with a letter or '@'."))
  }
  if (!grepl("^[A-Za-z@][A-Za-z0-9._@#$]*$", name)) {
    return(list(valid = FALSE,
                reason = "Variable name may only contain letters, digits, and . _ @ # $."))
  }
  if (grepl("\\.$", name)) {
    return(list(valid = FALSE, reason = "Variable name cannot end with a dot ('.')."))
  }
  if (toupper(name) %in% SPSS_RESERVED_WORDS) {
    return(list(valid = FALSE,
                reason = paste0("'", name, "' is an SPSS reserved keyword.")))
  }

  other_names <- as.character(existing_names)
  if (!is.null(current_name) && length(current_name) == 1L && !is.na(current_name)) {
    idx <- match(current_name, other_names)
    if (!is.na(idx)) other_names <- other_names[-idx]
  }
  if (tolower(name) %in% tolower(other_names)) {
    return(list(valid = FALSE,
                reason = paste0("Variable name '", name,
                                "' already exists (names are case-insensitive).")))
  }

  list(valid = TRUE, reason = "")
}

#' Return TRUE if `name` is a valid SPSS variable name
is_valid_spss_name <- function(name, existing_names = character(0), current_name = NULL) {
  isTRUE(validate_spss_name(name, existing_names = existing_names,
                            current_name = current_name)$valid)
}

#' Generate a unique valid SPSS variable name
.next_unique_spss_name <- function(existing_names, prefix = "var") {
  existing_lower <- tolower(as.character(existing_names))
  i <- 1L
  repeat {
    cand <- paste0(prefix, i)
    if (!(tolower(cand) %in% existing_lower) && is_valid_spss_name(cand, existing_names)) {
      return(cand)
    }
    i <- i + 1L
  }
}

# ---------------------------
# 4. Type Conversion Preview & Variable Editing
# ---------------------------

#' Convert column values to a target SPSS type and report how many values become NA
.convert_column_values <- function(col, new_type) {
  new_type <- .normalize_spss_type(new_type)
  old_type <- spss_var_type(col)
  raw <- .bare_values(col)

  if (identical(old_type, new_type)) {
    return(list(values = raw, n_lost = 0L, n_non_missing = sum(!is.na(raw))))
  }

  n_non_missing <- sum(!is.na(raw))

  if (identical(new_type, "String")) {
    if (identical(old_type, "Date")) {
      res <- ifelse(is.na(raw), NA_character_, format(as.Date(raw), "%Y-%m-%d"))
    } else {
      res <- ifelse(is.na(raw), NA_character_, as.character(raw))
    }
    return(list(values = res, n_lost = 0L, n_non_missing = n_non_missing))
  }

  if (identical(new_type, "Numeric")) {
    if (identical(old_type, "Date")) {
      res <- as.numeric(as.Date(raw))
      n_lost <- sum(!is.na(raw) & is.na(res))
      return(list(values = res, n_lost = as.integer(n_lost), n_non_missing = n_non_missing))
    }
    # String -> Numeric
    trimmed <- trimws(as.character(raw))
    res <- suppressWarnings(as.numeric(ifelse(is.na(trimmed) | !nzchar(trimmed),
                                              NA_character_, trimmed)))
    res[!is.finite(res)] <- NA_real_
    n_lost <- sum(!is.na(raw) & is.na(res))
    return(list(values = res, n_lost = as.integer(n_lost), n_non_missing = n_non_missing))
  }

  # Target is Date
  if (identical(old_type, "Numeric")) {
    num <- as.numeric(raw)
    res <- as.Date(ifelse(is.finite(num), num, NA_real_), origin = "1970-01-01")
    n_lost <- sum(!is.na(raw) & is.na(res))
    return(list(values = res, n_lost = as.integer(n_lost), n_non_missing = n_non_missing))
  }

  # String -> Date
  res <- .parse_date_vec(raw)
  n_lost <- sum(!is.na(raw) & is.na(res))
  list(values = res, n_lost = as.integer(n_lost), n_non_missing = n_non_missing)
}

#' Preview a variable type change, reporting how many values would be lost
preview_type_change <- function(df, name, new_type) {
  if (is.null(df) || !is.data.frame(df) || !(name %in% names(df))) {
    stop("Variable '", name, "' not found.", call. = FALSE)
  }
  new_type <- .normalize_spss_type(new_type)
  col <- df[[name]]
  old_type <- spss_var_type(col)
  conv <- .convert_column_values(col, new_type)

  list(
    name = name,
    old_type = old_type,
    new_type = new_type,
    changed = !identical(old_type, new_type),
    n_lost = conv$n_lost,
    n_non_missing = conv$n_non_missing
  )
}

#' Update a single Variable View attribute on a column
set_variable <- function(df, name, field, value) {
  if (is.null(df) || !is.data.frame(df) || !(name %in% names(df))) {
    stop("Variable '", name, "' not found.", call. = FALSE)
  }
  if (is.null(field) || length(field) != 1L || is.na(field)) {
    stop("Invalid field name.", call. = FALSE)
  }

  field_key <- tolower(trimws(as.character(field)))
  col <- df[[name]]
  col_type <- spss_var_type(col)

  if (identical(field_key, "name")) {
    new_name <- if (is.null(value) || length(value) == 0L) "" else as.character(value[1L])
    chk <- validate_spss_name(new_name, existing_names = names(df), current_name = name)
    if (!chk$valid) stop(chk$reason, call. = FALSE)
    names(df)[match(name, names(df))] <- new_name
    return(df)
  }

  if (identical(field_key, "type")) {
    new_type <- .normalize_spss_type(value)
    if (identical(col_type, new_type)) return(df)

    conv <- .convert_column_values(col, new_type)
    lbl <- attr(col, "label", exact = TRUE)
    old_labels <- attr(col, "labels")
    old_na_vals <- attr(col, "na_values")

    new_labels <- NULL
    new_na_vals <- NULL
    new_fmt <- NULL

    if (identical(new_type, "Date")) {
      new_fmt <- "DATE11"
    } else if (identical(new_type, "Numeric")) {
      new_fmt <- "F8.2"
      if (!is.null(old_labels) && length(old_labels) > 0L) {
        c_num <- suppressWarnings(as.numeric(unname(old_labels)))
        if (all(!is.na(c_num) & is.finite(c_num)) && anyDuplicated(c_num) == 0L) {
          new_labels <- stats::setNames(c_num, names(old_labels))
        }
      }
      if (!is.null(old_na_vals) && length(old_na_vals) > 0L) {
        m_num <- suppressWarnings(as.numeric(old_na_vals))
        if (all(!is.na(m_num) & is.finite(m_num))) {
          new_na_vals <- unique(m_num)
        }
      }
    } else {
      # String
      new_fmt <- NULL
      if (!is.null(old_labels) && length(old_labels) > 0L) {
        new_labels <- stats::setNames(as.character(unname(old_labels)), names(old_labels))
      }
      if (!is.null(old_na_vals) && length(old_na_vals) > 0L) {
        new_na_vals <- unique(as.character(old_na_vals))
      }
    }

    df[[name]] <- .build_spss_column(
      raw = conv$values,
      type = new_type,
      label = lbl,
      labels = new_labels,
      na_values = new_na_vals,
      na_range = NULL,
      format_spss = new_fmt
    )
    return(df)
  }

  if (identical(field_key, "label")) {
    new_lbl <- if (is.null(value) || length(value) == 0L || is.na(value[1L])) {
      ""
    } else {
      as.character(value[1L])
    }
    if (is.factor(col)) {
      attr(col, "label") <- if (nzchar(new_lbl)) new_lbl else NULL
      df[[name]] <- col
      return(df)
    }
    df[[name]] <- .build_spss_column(
      raw = .bare_values(col),
      type = col_type,
      label = new_lbl,
      labels = attr(col, "labels"),
      na_values = attr(col, "na_values"),
      na_range = attr(col, "na_range"),
      format_spss = attr(col, "format.spss")
    )
    return(df)
  }

  if (identical(field_key, "values")) {
    parsed_labels <- parse_value_labels(value, type = col_type)
    df[[name]] <- .build_spss_column(
      raw = .bare_values(col),
      type = col_type,
      label = attr(col, "label", exact = TRUE),
      labels = parsed_labels,
      na_values = attr(col, "na_values"),
      na_range = attr(col, "na_range"),
      format_spss = attr(col, "format.spss")
    )
    return(df)
  }

  if (identical(field_key, "missing")) {
    parsed_miss <- parse_missing_values(value, type = col_type)
    df[[name]] <- .build_spss_column(
      raw = .bare_values(col),
      type = col_type,
      label = attr(col, "label", exact = TRUE),
      labels = attr(col, "labels"),
      na_values = parsed_miss$na_values,
      na_range = parsed_miss$na_range,
      format_spss = attr(col, "format.spss")
    )
    return(df)
  }

  if (identical(field_key, "decimals")) {
    dec_str <- if (is.null(value) || length(value) == 0L || is.na(value[1L])) {
      ""
    } else {
      trimws(as.character(value[1L]))
    }
    if (!grepl("^[0-9]+$", dec_str)) {
      stop("Decimals must be an integer between 0 and 16.", call. = FALSE)
    }
    dec <- suppressWarnings(as.integer(dec_str))
    if (is.na(dec) || dec < 0L || dec > 16L) {
      stop("Decimals must be an integer between 0 and 16.", call. = FALSE)
    }
    if (!identical(col_type, "Numeric")) {
      if (dec != 0L) {
        stop("Decimals only apply to Numeric variables (must be 0 for ", col_type, ").",
             call. = FALSE)
      }
      return(df)
    }

    old_fmt <- attr(col, "format.spss")
    prefix <- "F"
    old_w <- 8L
    if (!is.null(old_fmt) && is.character(old_fmt) &&
        grepl("^[A-Za-z]+[0-9]+", old_fmt)) {
      prefix <- sub("^([A-Za-z]+).*$", "\\1", old_fmt)
      parsed_w <- suppressWarnings(as.integer(sub("^[A-Za-z]+([0-9]+).*$", "\\1", old_fmt)))
      if (!is.na(parsed_w) && parsed_w > 0L) old_w <- parsed_w
    }
    new_w <- max(old_w, dec + 2L)
    new_fmt <- sprintf("%s%d.%d", prefix, new_w, dec)

    df[[name]] <- .build_spss_column(
      raw = .bare_values(col),
      type = "Numeric",
      label = attr(col, "label", exact = TRUE),
      labels = attr(col, "labels"),
      na_values = attr(col, "na_values"),
      na_range = attr(col, "na_range"),
      format_spss = new_fmt
    )
    return(df)
  }

  stop("Unknown Variable View field: '", field, "'.", call. = FALSE)
}

# ---------------------------
# 5. Cell Editing with Strict Type Checking
# ---------------------------

#' Set a single cell value with strict type checking (reject bad input, never silently NA)
set_cell <- function(df, row, col, value, match_label = FALSE) {
  if (is.null(df) || !is.data.frame(df)) {
    stop("Expected a data.frame.", call. = FALSE)
  }
  if (!is.numeric(row) || length(row) != 1L || is.na(row) ||
      row < 1L || row > nrow(df) || row != as.integer(row)) {
    stop("Row index out of bounds: ", row, ".", call. = FALSE)
  }
  row <- as.integer(row)

  if (is.numeric(col)) {
    if (length(col) != 1L || is.na(col) || col < 1L || col > ncol(df) ||
        col != as.integer(col)) {
      stop("Column index out of bounds: ", col, ".", call. = FALSE)
    }
    col_name <- names(df)[as.integer(col)]
  } else if (is.character(col) && length(col) == 1L && col %in% names(df)) {
    col_name <- col
  } else {
    stop("Column not found: '", col, "'.", call. = FALSE)
  }

  if (!is.null(value) && length(value) > 1L) {
    stop("Cell value must be a single scalar.", call. = FALSE)
  }

  x <- df[[col_name]]
  col_type <- spss_var_type(x)
  val_labels <- attr(x, "labels")
  is_missing_input <- is.null(value) || length(value) == 0L || is.na(value)

  if (identical(col_type, "Numeric")) {
    if (is_missing_input || (is.character(value) && !nzchar(trimws(value)))) {
      new_val <- NA_real_
    } else if (is.numeric(value)) {
      if (!is.finite(value)) {
        stop("Numeric value must be finite for variable '", col_name, "'.", call. = FALSE)
      }
      new_val <- as.numeric(value)
    } else if (is.character(value)) {
      s <- trimws(value)
      matched_from_lbl <- FALSE
      if (isTRUE(match_label) && !is.null(val_labels) && length(val_labels) > 0L) {
        m_idx <- match(s, names(val_labels))
        if (!is.na(m_idx)) {
          new_val <- as.numeric(unname(val_labels[m_idx]))
          matched_from_lbl <- TRUE
        }
      }
      if (!matched_from_lbl) {
        num <- suppressWarnings(as.numeric(s))
        if (is.na(num) || !is.finite(num)) {
          stop("Invalid numeric value '", value, "' for variable '", col_name, "'.",
               call. = FALSE)
        }
        new_val <- num
      }
    } else {
      stop("Invalid numeric value for variable '", col_name, "'.", call. = FALSE)
    }

    raw <- .bare_values(x)
    raw <- as.numeric(raw)
    raw[row] <- new_val
    df[[col_name]] <- .build_spss_column(
      raw = raw,
      type = "Numeric",
      label = attr(x, "label", exact = TRUE),
      labels = val_labels,
      na_values = attr(x, "na_values"),
      na_range = attr(x, "na_range"),
      format_spss = attr(x, "format.spss")
    )
    return(df)
  }

  if (identical(col_type, "Date")) {
    if (is_missing_input || (is.character(value) && !nzchar(trimws(value)))) {
      new_val <- as.Date(NA)
    } else if (inherits(value, "Date") || inherits(value, "POSIXt")) {
      new_val <- as.Date(value)
    } else if (is.character(value)) {
      new_val <- .parse_date_scalar(value)
      if (is.na(new_val)) {
        stop("Invalid date '", value, "' for variable '", col_name,
             "'. Use YYYY-MM-DD format.", call. = FALSE)
      }
    } else {
      stop("Invalid date value for variable '", col_name,
           "'. Use YYYY-MM-DD format.", call. = FALSE)
    }

    raw <- .bare_values(x)
    raw[row] <- new_val
    df[[col_name]] <- .build_spss_column(
      raw = raw,
      type = "Date",
      label = attr(x, "label", exact = TRUE),
      format_spss = attr(x, "format.spss")
    )
    return(df)
  }

  # String (includes plain character, character haven_labelled, factor, logical)
  if (is_missing_input) {
    new_val <- NA_character_
  } else {
    s <- as.character(value)
    if (isTRUE(match_label) && !is.null(val_labels) && length(val_labels) > 0L) {
      m_idx <- match(trimws(s), names(val_labels))
      if (!is.na(m_idx)) {
        s <- as.character(unname(val_labels[m_idx]))
      }
    }
    new_val <- s
  }

  if (is.factor(x)) {
    lbl <- attr(x, "label", exact = TRUE)
    fmt <- attr(x, "format.spss")
    if (!is.na(new_val) && !(new_val %in% levels(x))) {
      levels(x) <- c(levels(x), new_val)
    }
    x[row] <- new_val
    if (!is.null(lbl)) attr(x, "label") <- lbl
    if (!is.null(fmt)) attr(x, "format.spss") <- fmt
    df[[col_name]] <- x
    return(df)
  }

  raw <- as.character(.bare_values(x))
  raw[row] <- new_val
  df[[col_name]] <- .build_spss_column(
    raw = raw,
    type = "String",
    label = attr(x, "label", exact = TRUE),
    labels = val_labels,
    na_values = attr(x, "na_values"),
    na_range = NULL,
    format_spss = attr(x, "format.spss")
  )
  df
}

# ---------------------------
# 6. Variable Structure Operations
# ---------------------------

#' Add a new variable to the data.frame
add_variable <- function(df, name = NULL, type = "Numeric", label = NULL) {
  if (is.null(df)) {
    df <- data.frame()
  }
  if (!is.data.frame(df)) {
    stop("Expected a data.frame.", call. = FALSE)
  }

  type <- .normalize_spss_type(type)
  if (is.null(name) || length(name) == 0L || is.na(name[1L]) || !nzchar(name[1L])) {
    name <- .next_unique_spss_name(names(df), prefix = "var")
  } else {
    name <- as.character(name[1L])
    chk <- validate_spss_name(name, existing_names = names(df))
    if (!chk$valid) stop(chk$reason, call. = FALSE)
  }

  n <- nrow(df)
  new_col <- switch(type,
    "Numeric" = .build_spss_column(rep(NA_real_, n), "Numeric",
                                   label = label, format_spss = "F8.2"),
    "String"  = .build_spss_column(rep(NA_character_, n), "String",
                                   label = label),
    "Date"    = .build_spss_column(as.Date(rep(NA_real_, n), origin = "1970-01-01"),
                                   "Date", label = label, format_spss = "DATE11")
  )

  if (ncol(df) == 0L) {
    out <- stats::setNames(list(new_col), name)
    return(structure(out, class = "data.frame", row.names = .set_row_names(n)))
  }

  df[[name]] <- new_col
  df
}

#' Duplicate an existing variable (values + all metadata) immediately after it
duplicate_variable <- function(df, name, new_name = NULL) {
  if (is.null(df) || !is.data.frame(df) || !(name %in% names(df))) {
    stop("Variable '", name, "' not found.", call. = FALSE)
  }

  if (is.null(new_name) || length(new_name) == 0L || is.na(new_name[1L]) || !nzchar(new_name[1L])) {
    base <- sub("\\.+$", "", name)
    if (!grepl("^[A-Za-z@]", base)) base <- paste0("v_", base)
    base <- gsub("[^A-Za-z0-9._@#$]", "_", base)
    base <- substr(base, 1L, 55L)
    cand <- paste0(base, "_copy")
    if (is_valid_spss_name(cand, existing_names = names(df))) {
      new_name <- cand
    } else {
      new_name <- .next_unique_spss_name(names(df), prefix = paste0(base, "_copy"))
    }
  } else {
    new_name <- as.character(new_name[1L])
    chk <- validate_spss_name(new_name, existing_names = names(df))
    if (!chk$valid) stop(chk$reason, call. = FALSE)
  }

  cols <- names(df)
  pos <- match(name, cols)
  df[[new_name]] <- df[[name]]

  new_order <- append(cols, new_name, after = pos)
  df[, new_order, drop = FALSE]
}

#' Delete one or more variables from the data.frame
delete_variable <- function(df, name) {
  if (is.null(df) || !is.data.frame(df)) {
    stop("Expected a data.frame.", call. = FALSE)
  }
  name <- as.character(name)
  missing_cols <- setdiff(name, names(df))
  if (length(missing_cols) > 0L) {
    stop("Variable(s) not found: ", paste(missing_cols, collapse = ", "), ".",
         call. = FALSE)
  }
  keep <- setdiff(names(df), name)
  if (length(keep) == 0L) {
    return(structure(list(), class = "data.frame",
                     row.names = .set_row_names(nrow(df))))
  }
  df[, keep, drop = FALSE]
}

#' Move a variable up (left) or down (right) by one position
move_variable <- function(df, name, direction = c("up", "down")) {
  if (is.null(df) || !is.data.frame(df) || !(name %in% names(df))) {
    stop("Variable '", name, "' not found.", call. = FALSE)
  }
  direction <- match.arg(direction)
  cols <- names(df)
  idx <- match(name, cols)

  if (identical(direction, "up")) {
    if (idx <= 1L) return(df)
    cols[c(idx - 1L, idx)] <- cols[c(idx, idx - 1L)]
  } else {
    if (idx >= length(cols)) return(df)
    cols[c(idx, idx + 1L)] <- cols[c(idx + 1L, idx)]
  }
  df[, cols, drop = FALSE]
}

# ---------------------------
# 7. Row Operations (Metadata-Preserving)
# ---------------------------

#' Append n blank rows while preserving all column metadata
add_row <- function(df, n = 1L) {
  if (is.null(df) || !is.data.frame(df)) {
    stop("Expected a data.frame.", call. = FALSE)
  }
  n <- as.integer(n)
  if (is.na(n) || n < 1L) {
    stop("Number of rows to add must be a positive integer.", call. = FALSE)
  }

  new_nrow <- nrow(df) + n
  if (ncol(df) == 0L) {
    return(structure(list(), class = "data.frame",
                     row.names = .set_row_names(new_nrow)))
  }

  cols <- lapply(df, function(x) {
    lbl <- attr(x, "label", exact = TRUE)
    fmt <- attr(x, "format.spss")

    if (haven::is.labelled(x)) {
      raw <- .bare_values(x)
      pad <- if (is.character(raw)) rep(NA_character_, n) else rep(NA_real_, n)
      return(.build_spss_column(
        raw = c(raw, pad),
        type = spss_var_type(x),
        label = lbl,
        labels = attr(x, "labels"),
        na_values = attr(x, "na_values"),
        na_range = attr(x, "na_range"),
        format_spss = fmt
      ))
    }

    if (is.factor(x)) {
      res <- factor(c(as.character(x), rep(NA_character_, n)),
                    levels = levels(x), ordered = is.ordered(x))
    } else if (inherits(x, "Date")) {
      res <- c(x, as.Date(rep(NA_real_, n), origin = "1970-01-01"))
    } else if (inherits(x, "POSIXct")) {
      tz <- attr(x, "tzone")
      res <- c(x, as.POSIXct(rep(NA_real_, n), origin = "1970-01-01",
                             tz = if (is.null(tz)) "" else tz))
    } else {
      pad <- rep(NA, n)
      storage.mode(pad) <- storage.mode(x)
      res <- c(x, pad)
    }

    if (!is.null(lbl)) attr(res, "label") <- lbl
    if (!is.null(fmt)) attr(res, "format.spss") <- fmt
    res
  })

  structure(cols, class = "data.frame", row.names = .set_row_names(new_nrow))
}

#' Delete specified 1-based rows while preserving all column metadata
delete_rows <- function(df, rows) {
  if (is.null(df) || !is.data.frame(df)) {
    stop("Expected a data.frame.", call. = FALSE)
  }
  if (is.null(rows) || length(rows) == 0L) return(df)
  rows <- as.integer(rows)
  if (any(is.na(rows)) || any(rows < 1L) || any(rows > nrow(df))) {
    stop("Row indices out of bounds.", call. = FALSE)
  }
  keep <- setdiff(seq_len(nrow(df)), unique(rows))
  .subset_rows_preserve(df, keep)
}

#' Sort rows by a column (ascending or descending) while preserving metadata
sort_rows <- function(df, col, decreasing = FALSE) {
  if (is.null(df) || !is.data.frame(df)) {
    stop("Expected a data.frame.", call. = FALSE)
  }
  if (is.numeric(col)) {
    if (length(col) != 1L || is.na(col) || col < 1L || col > ncol(df)) {
      stop("Column index out of bounds.", call. = FALSE)
    }
    col_name <- names(df)[as.integer(col)]
  } else if (is.character(col) && length(col) == 1L && col %in% names(df)) {
    col_name <- col
  } else {
    stop("Column not found: '", col, "'.", call. = FALSE)
  }

  if (nrow(df) <= 1L) return(df)

  key <- df[[col_name]]
  if (haven::is.labelled(key)) {
    key <- .bare_values(key)
  }
  ord <- order(key, decreasing = isTRUE(decreasing), na.last = TRUE)
  .subset_rows_preserve(df, ord)
}

# ---------------------------
# 8. Display & Undo Helpers
# ---------------------------

#' Prepare a fast DT-friendly data.frame for Data View (raw codes or value labels)
editor_display_data <- function(df, show_labels = FALSE) {
  if (is.null(df) || !is.data.frame(df)) return(NULL)
  if (ncol(df) == 0L) {
    return(structure(list(), class = "data.frame",
                     row.names = .set_row_names(nrow(df))))
  }

  cols <- lapply(df, function(x) {
    if (inherits(x, "Date")) {
      return(ifelse(is.na(x), NA_character_, format(x, "%Y-%m-%d")))
    }
    if (inherits(x, "POSIXt")) {
      d <- as.Date(x)
      return(ifelse(is.na(d), NA_character_, format(d, "%Y-%m-%d")))
    }
    if (is.factor(x)) {
      return(as.character(x))
    }

    val_labels <- attr(x, "labels")
    raw <- unclass(x)
    attributes(raw) <- NULL

    if (isTRUE(show_labels) && !is.null(val_labels) && length(val_labels) > 0L) {
      if (is.numeric(raw)) {
        idx <- match(as.numeric(raw), as.numeric(unname(val_labels)))
      } else {
        idx <- match(as.character(raw), as.character(unname(val_labels)))
      }
      out <- ifelse(is.na(raw), NA_character_, as.character(raw))
      hit <- !is.na(idx)
      if (any(hit)) out[hit] <- names(val_labels)[idx[hit]]
      return(out)
    }

    raw
  })

  structure(cols, class = "data.frame", row.names = .set_row_names(nrow(df)))
}

#' Push a snapshot onto a bounded undo stack (default last 10 changes)
push_undo_state <- function(stack, df, max_depth = 10L) {
  if (is.null(stack)) stack <- list()
  stack <- c(stack, list(df))
  if (length(stack) > max_depth) {
    stack <- stack[seq.int(length(stack) - max_depth + 1L, length(stack))]
  }
  stack
}

#' haven::write_sav() rejects names SPSS cannot hold (e.g. "Tumor Size" from a
#' CSV): rename those on the way out and keep the original as the label.
write_spss <- function(df, path) {
  old <- names(df)
  new <- sub("\\.+$", "", gsub("[^A-Za-z0-9._@#$]", "_", old))
  bad <- !grepl("^[A-Za-z@]", new)
  new[bad] <- paste0("v_", new[bad])
  new <- substr(new, 1L, 60L)
  new <- ifelse(toupper(new) %in% SPSS_RESERVED_WORDS, paste0(new, "_"), new)
  dup <- duplicated(toupper(new))
  if (any(dup)) new[dup] <- paste0(new[dup], "_", which(dup))
  for (i in which(new != old)) {
    if (is.null(attr(df[[i]], "label", exact = TRUE))) attr(df[[i]], "label") <- old[i]
  }
  names(df) <- new
  haven::write_sav(df, path)
}
