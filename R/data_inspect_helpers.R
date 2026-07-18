# ============================================================================
# Data inspection helpers — Variable Inspector & Missing Data summaries
# ============================================================================

#' Whitelisted functions/operators for the Data Transform "Compute" box.
#' Only these calls (plus data-frame column references) may appear in a
#' user-typed expression; assignment, `::`, and arbitrary function calls
#' (e.g. system(), eval(), get()) are rejected before eval() ever runs.
.safe_eval_allowed_fns <- c(
  "+", "-", "*", "/", "^", "%%", "%/%",
  "<", ">", "<=", ">=", "==", "!=", "&", "&&", "|", "||", "!", "~",
  "(", "[", "[[", "c",
  "log", "log2", "log10", "sqrt", "abs", "exp", "round",
  "ifelse", "case_when", "as.numeric", "as.factor", "as.character",
  "is.na", "pmin", "pmax"
)

#' Recursively reject any call not in .safe_eval_allowed_fns
.safe_eval_check <- function(e) {
  if (is.call(e)) {
    fn <- e[[1]]
    if (!is.symbol(fn) || !(as.character(fn) %in% .safe_eval_allowed_fns)) {
      stop("Expression uses a disallowed function or operator: ",
           if (is.symbol(fn)) as.character(fn) else deparse(fn), call. = FALSE)
    }
    for (arg in as.list(e)[-1]) .safe_eval_check(arg)
  }
  invisible(TRUE)
}

#' Parse and evaluate a user "Compute" expression against a data frame,
#' rejecting anything outside the fixed whitelist above before eval() runs.
safe_eval_transform <- function(expr_text, df) {
  parsed <- tryCatch(parse(text = expr_text), error = function(e) {
    stop("Could not parse expression: ", conditionMessage(e), call. = FALSE)
  })
  for (e in parsed) .safe_eval_check(e)
  eval(parsed, envir = df)
}

#' Coerce a single value to a short display string
.safe_display <- function(x, max_len = 40L) {
  if (length(x) != 1L || is.na(x)) return("")
  if (inherits(x, "labelled") && requireNamespace("haven", quietly = TRUE)) {
    x <- haven::as_factor(x)[1]
  }
  substr(as.character(x), 1L, max_len)
}

#' Classify a column for the variable inspector
.var_type_label <- function(x) {
  if (is.factor(x)) return("Factor")
  if (is.numeric(x)) return("Numeric")
  if (is.character(x)) return("Character")
  if (is.logical(x)) return("Logical")
  if (inherits(x, "Date")) return("Date")
  if (inherits(x, "POSIXt")) return("DateTime")
  if (inherits(x, "labelled")) return("Labelled")
  class(x)[1]
}

#' Levels/categories or numeric summary preview
.var_detail_label <- function(x, type_label) {
  if (type_label %in% c("Factor", "Labelled")) {
    lv <- levels(as.factor(x))
    n <- length(lv)
    if (n == 0L) return("—")
    preview <- paste(head(lv, 5L), collapse = ", ")
    if (n > 5L) paste0(preview, " … (", n, " levels)") else paste0(preview, " (", n, " levels)")
  } else if (type_label == "Numeric") {
    xn <- suppressWarnings(as.numeric(x))
    xn <- xn[!is.na(xn)]
    if (length(xn) == 0L) return("—")
    sprintf(
      "mean %s, sd %s, range [%s, %s]",
      signif(mean(xn), 4), signif(stats::sd(xn), 4),
      signif(min(xn), 4), signif(max(xn), 4)
    )
  } else if (type_label %in% c("Character", "Logical")) {
    paste0(length(unique(na.omit(x))), " unique values")
  } else {
    "—"
  }
}

#' Build variable inspector table for gt / DT display
inspect_variables <- function(df) {
  if (is.null(df) || !is.data.frame(df) || ncol(df) == 0L) {
    return(NULL)
  }

  types <- vapply(df, .var_type_label, character(1L))

  data.frame(
    Variable = names(df),
    Type = types,
    Missing = vapply(df, function(x) sum(is.na(x)), integer(1L)),
    `Missing %` = vapply(df, function(x) round(mean(is.na(x)) * 100, 1), numeric(1L)),
    Unique = vapply(df, function(x) length(unique(na.omit(x))), integer(1L)),
    `Levels / Stats` = mapply(.var_detail_label, df, types, SIMPLIFY = TRUE, USE.NAMES = FALSE),
    Sample = vapply(df, function(x) {
      vals <- na.omit(unique(x))
      if (length(vals) == 0L) return("")
      paste(vapply(head(vals, 4L), .safe_display, character(1L)), collapse = ", ")
    }, character(1L)),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

#' Missing-data summary: totals plus per-variable counts
summarize_missing <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) {
    return(NULL)
  }

  n <- nrow(df)
  n_complete <- sum(complete.cases(df))
  miss_counts <- vapply(df, function(x) sum(is.na(x)), integer(1L))

  by_variable <- data.frame(
    Variable = names(df),
    Missing = miss_counts,
    `Missing %` = round(miss_counts / n * 100, 1),
    Present = n - miss_counts,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  by_variable <- by_variable[order(-by_variable$Missing, by_variable$Variable), ]
  rownames(by_variable) <- NULL

  list(
    n = n,
    n_vars = ncol(df),
    n_complete = n_complete,
    pct_complete = round(n_complete / n * 100, 1),
    n_incomplete = n - n_complete,
    by_variable = by_variable
  )
}
