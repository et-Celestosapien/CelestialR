library(testthat)

if (!exists("as_analysis", mode = "function")) {
  root_dir <- if (exists("CELESTIAL_APP_ROOT", envir = .GlobalEnv)) {
    get("CELESTIAL_APP_ROOT", envir = .GlobalEnv)
  } else if (file.exists("R/editor_helpers.R")) {
    "."
  } else {
    "../.."
  }
  source(file.path(root_dir, "R", "editor_helpers.R"))
}

test_that("write_sav -> read_sav(user_na = TRUE) round trip keeps labels, missing values, and formats", {
  skip_if_not_installed("haven")

  df <- data.frame(
    sex = c(1, 2, 9, 1),
    score = c(10.5, 95, -1, 22.25),
    age = c(45, 62, 999, 51),
    arm = c("A1", "A2", "UK", "A1"),
    enroll_date = as.Date(c("2024-01-15", "2024-03-20", NA, "2024-06-01")),
    stringsAsFactors = FALSE
  )

  df <- set_variable(df, "sex", "Label", "Patient Sex")
  df <- set_variable(df, "sex", "Values", "1=Male; 2=Female; 9=Unknown")
  df <- set_variable(df, "sex", "Missing", "9")
  df <- set_variable(df, "sex", "Decimals", 0)

  df <- set_variable(df, "score", "Label", "Symptom Score")
  df <- set_variable(df, "score", "Missing", "90 thru 99, -1")
  df <- set_variable(df, "score", "Decimals", 2)

  df <- set_variable(df, "age", "Label", "Age at Diagnosis")
  df <- set_variable(df, "age", "Missing", "99, 999")
  df <- set_variable(df, "age", "Decimals", 1)

  df <- set_variable(df, "arm", "Label", "Treatment Arm")
  df <- set_variable(df, "arm", "Values", "A1=Control; A2=Experimental")
  df <- set_variable(df, "arm", "Missing", "UK")

  df <- set_variable(df, "enroll_date", "Label", "Enrollment Date")

  tf <- tempfile(fileext = ".sav")
  on.exit(unlink(tf, force = TRUE), add = TRUE)

  haven::write_sav(df, tf)
  df2 <- as.data.frame(haven::read_sav(tf, user_na = TRUE))

  # Variable labels
  expect_equal(attr(df2$sex, "label"), "Patient Sex")
  expect_equal(attr(df2$score, "label"), "Symptom Score")
  expect_equal(attr(df2$age, "label"), "Age at Diagnosis")
  expect_equal(attr(df2$arm, "label"), "Treatment Arm")
  expect_equal(attr(df2$enroll_date, "label"), "Enrollment Date")

  # Value labels
  expect_equal(attr(df2$sex, "labels"), c(Male = 1, Female = 2, Unknown = 9))
  expect_equal(attr(df2$arm, "labels"), c(Control = "A1", Experimental = "A2"))

  # Missing values & ranges
  expect_equal(attr(df2$sex, "na_values"), 9)
  expect_equal(attr(df2$score, "na_range"), c(90, 99))
  expect_equal(attr(df2$score, "na_values"), -1)
  expect_equal(attr(df2$age, "na_values"), c(99, 999))
  expect_equal(attr(df2$arm, "na_values"), "UK")

  # Decimals / formats
  expect_equal(spss_var_decimals(df2$sex), 0L)
  expect_equal(spss_var_decimals(df2$score), 2L)
  expect_equal(spss_var_decimals(df2$age), 1L)

  # Date preserved
  expect_true(inherits(df2$enroll_date, "Date"))
  expect_equal(as.Date(as.vector(unclass(df2$enroll_date)), origin = "1970-01-01"),
               as.Date(c("2024-01-15", "2024-03-20", NA, "2024-06-01")))

  # Variable table round-trip summary
  vt <- variable_table(df2)
  expect_equal(vt$Name, c("sex", "score", "age", "arm", "enroll_date"))
  expect_equal(vt$Type, c("Numeric", "Numeric", "Numeric", "String", "Date"))
  expect_equal(vt$Values[1], "1=Male; 2=Female; 9=Unknown")
  expect_equal(vt$Values[2], "")
  expect_equal(vt$Values[5], "")
  expect_equal(vt$Missing[2], "90 thru 99, -1")
  expect_equal(vt$Missing[5], "")
})

test_that("as_analysis converts labelled columns, user-missing values/ranges, and preserves numeric & dates", {
  skip_if_not_installed("haven")

  df <- data.frame(
    sex = haven::labelled_spss(
      c(1, 2, 3, 9, NA),
      labels = c(Male = 1, Female = 2, Unknown = 9),
      na_values = 9,
      label = "Sex"
    ),
    score = haven::labelled_spss(
      c(10, 90, 95, -1, 25),
      na_values = -1,
      na_range = c(90, 99),
      label = "Score"
    ),
    biomarker = haven::labelled(
      c(1.5, 2.5, 3.5, 4.5, 5.5),
      label = "Biomarker"
    ),
    arm = haven::labelled_spss(
      c("A", "B", "C", "U", NA),
      labels = c("Arm A" = "A", "Arm B" = "B"),
      na_values = "U",
      label = "Arm"
    ),
    dt = structure(
      as.Date(c("2024-01-01", "2024-02-01", NA, "2024-04-01", "2024-05-01")),
      label = "Visit Date",
      format.spss = "DATE11"
    ),
    stringsAsFactors = FALSE
  )

  out <- as_analysis(df)

  # Value-labelled numeric -> factor with labels, unlabelled value "3" kept, missing 9 -> NA
  expect_true(is.factor(out$sex))
  expect_equal(levels(out$sex), c("Male", "Female", "3"))
  expect_equal(as.character(out$sex), c("Male", "Female", "3", NA, NA))

  # Numeric with user-missing range + discrete value -> plain numeric with NA
  expect_true(is.numeric(out$score))
  expect_false(haven::is.labelled(out$score))
  expect_equal(out$score, c(10, NA, NA, NA, 25))

  # Labelled numeric without value labels -> stays plain numeric
  expect_true(is.numeric(out$biomarker))
  expect_false(haven::is.labelled(out$biomarker))
  expect_equal(out$biomarker, c(1.5, 2.5, 3.5, 4.5, 5.5))

  # Value-labelled string -> factor with labels, unlabelled "C" kept, "U" -> NA
  expect_true(is.factor(out$arm))
  expect_equal(levels(out$arm), c("Arm A", "Arm B", "C"))
  expect_equal(as.character(out$arm), c("Arm A", "Arm B", "C", NA, NA))

  # Dates stay Date
  expect_true(inherits(out$dt, "Date"))
  expect_equal(out$dt, as.Date(c("2024-01-01", "2024-02-01", NA, "2024-04-01", "2024-05-01")))

  # NULL safe
  expect_null(as_analysis(NULL))
})

test_that("is_valid_spss_name enforces SPSS naming rules and case-insensitive uniqueness", {
  # Valid names
  expect_true(is_valid_spss_name("age"))
  expect_true(is_valid_spss_name("@temp_1"))
  expect_true(is_valid_spss_name("a.b_c@d#e$1"))
  expect_true(is_valid_spss_name(paste(rep("a", 64), collapse = "")))

  # Invalid length / empty / non-string
  expect_false(is_valid_spss_name(""))
  expect_false(is_valid_spss_name(NA_character_))
  expect_false(is_valid_spss_name(NULL))
  expect_false(is_valid_spss_name(paste(rep("a", 65), collapse = "")))

  # Invalid starting characters
  expect_false(is_valid_spss_name("1var"))
  expect_false(is_valid_spss_name("_var"))
  expect_false(is_valid_spss_name(".var"))
  expect_false(is_valid_spss_name("#var"))
  expect_false(is_valid_spss_name("$var"))

  # Invalid characters and trailing dot
  expect_false(is_valid_spss_name("var."))
  expect_false(is_valid_spss_name("my var"))
  expect_false(is_valid_spss_name("var-1"))
  expect_false(is_valid_spss_name("var!"))

  # Reserved keywords (case-insensitive)
  for (kw in c("ALL", "all", "And", "BY", "eq", "GE", "gt", "LE", "lt", "NE", "not", "Or", "to", "WITH")) {
    expect_false(is_valid_spss_name(kw))
  }

  # Case-insensitive uniqueness
  expect_false(is_valid_spss_name("Age", existing_names = c("age", "sex")))
  expect_false(is_valid_spss_name("SEX", existing_names = c("age", "sex")))
  expect_true(is_valid_spss_name("Age", existing_names = c("age", "sex"), current_name = "age"))
  expect_true(is_valid_spss_name("height", existing_names = c("age", "sex")))
})

test_that("parse/format value labels and missing values validate and round-trip", {
  # Value labels
  vl_num <- parse_value_labels("1=Male; 2=Female", type = "Numeric")
  expect_equal(vl_num, c(Male = 1, Female = 2))
  expect_equal(format_value_labels(vl_num), "1=Male; 2=Female")

  vl_str <- parse_value_labels("A=Stage >= 3; B=Stage < 3", type = "String")
  expect_equal(vl_str, c("Stage >= 3" = "A", "Stage < 3" = "B"))
  expect_equal(format_value_labels(vl_str), "A=Stage >= 3; B=Stage < 3")

  expect_null(parse_value_labels("", type = "Numeric"))
  expect_error(parse_value_labels("abc=Male", type = "Numeric"))
  expect_error(parse_value_labels("1=Male; 1=Other", type = "Numeric"))
  expect_error(parse_value_labels("missing_equals", type = "Numeric"))
  expect_error(parse_value_labels("1=Yes", type = "Date"))

  # Missing values
  m1 <- parse_missing_values("9, 99", type = "Numeric")
  expect_equal(m1$na_values, c(9, 99))
  expect_null(m1$na_range)
  expect_equal(format_missing_values(m1$na_values, m1$na_range), "9, 99")

  m2 <- parse_missing_values("90 thru 99", type = "Numeric")
  expect_null(m2$na_values)
  expect_equal(m2$na_range, c(90, 99))
  expect_equal(format_missing_values(m2$na_values, m2$na_range), "90 thru 99")

  m3 <- parse_missing_values("90 thru 99, -1", type = "Numeric")
  expect_equal(m3$na_values, -1)
  expect_equal(m3$na_range, c(90, 99))
  expect_equal(format_missing_values(m3$na_values, m3$na_range), "90 thru 99, -1")

  # Invalid missing specifications
  expect_error(parse_missing_values("1, 2, 3, 4", type = "Numeric"))
  expect_error(parse_missing_values("90 thru 99, -1, -2", type = "Numeric"))
  expect_error(parse_missing_values("99 thru 90", type = "Numeric"))
  expect_error(parse_missing_values("A thru Z", type = "String"))
  expect_error(parse_missing_values("9", type = "Date"))
})

test_that("set_cell rejects bad input and never silently coerces to NA", {
  skip_if_not_installed("haven")

  df <- data.frame(
    age = haven::labelled_spss(c(25, 40, 99), na_values = 99, label = "Age"),
    sex = haven::labelled(c(1, 2, 1), c(Male = 1, Female = 2), label = "Sex"),
    code = c("A", "B", "C"),
    dt = as.Date(c("2024-01-01", "2024-02-01", "2024-03-01")),
    stringsAsFactors = FALSE
  )

  # Reject invalid numeric
  expect_error(set_cell(df, 1, "age", "not_a_number"))
  expect_error(set_cell(df, 1, "age", "12x"))
  expect_error(set_cell(df, 1, "age", "Inf"))

  # Reject invalid date
  expect_error(set_cell(df, 1, "dt", "not-a-date"))
  expect_error(set_cell(df, 1, "dt", "2024-02-30"))
  expect_error(set_cell(df, 1, "dt", "2024-13-01"))

  # Reject out-of-bounds row / col
  expect_error(set_cell(df, 0, "age", 30))
  expect_error(set_cell(df, 10, "age", 30))
  expect_error(set_cell(df, 1, "missing_col", 30))

  # Valid numeric edit preserves metadata
  df2 <- set_cell(df, 1, "age", "33.5")
  expect_equal(as.numeric(df2$age[1]), 33.5)
  expect_equal(attr(df2$age, "na_values"), 99)
  expect_equal(attr(df2$age, "label"), "Age")

  # Clearing cell via empty string sets NA explicitly
  df3 <- set_cell(df, 1, "age", "")
  expect_true(is.na(df3$age[1]))

  # Valid date edit
  df4 <- set_cell(df, 2, "dt", "2024-05-15")
  expect_equal(as.Date(df4$dt[2]), as.Date("2024-05-15"))

  # Label matching when enabled in Data View
  expect_error(set_cell(df, 1, "sex", "Female", match_label = FALSE))
  df5 <- set_cell(df, 1, "sex", "Female", match_label = TRUE)
  expect_equal(as.numeric(df5$sex[1]), 2)
  expect_error(set_cell(df, 1, "sex", "InvalidLabel", match_label = TRUE))
})

test_that("add, duplicate, delete, move variable and add, delete, sort rows preserve metadata", {
  skip_if_not_installed("haven")

  df <- data.frame(
    id = c(3, 1, 2),
    sex = haven::labelled_spss(
      c(2, 1, 9),
      labels = c(Male = 1, Female = 2),
      na_values = 9,
      label = "Patient Sex"
    ),
    stringsAsFactors = FALSE
  )
  attr(df$id, "label") <- "Subject ID"
  attr(df$id, "format.spss") <- "F8.0"

  # Add variable
  df1 <- add_variable(df, name = "notes", type = "String", label = "Clinical Notes")
  expect_equal(names(df1), c("id", "sex", "notes"))
  expect_equal(attr(df1$notes, "label"), "Clinical Notes")
  expect_error(add_variable(df, name = "ALL"))
  expect_error(add_variable(df, name = "ID"))

  # Duplicate variable
  df2 <- duplicate_variable(df1, "sex")
  expect_equal(names(df2), c("id", "sex", "sex_copy", "notes"))
  expect_equal(attr(df2$sex_copy, "label"), "Patient Sex")
  expect_equal(attr(df2$sex_copy, "labels"), c(Male = 1, Female = 2))
  expect_equal(attr(df2$sex_copy, "na_values"), 9)

  # Move variable up / down
  df3 <- move_variable(df2, "notes", "up")
  expect_equal(names(df3), c("id", "sex", "notes", "sex_copy"))
  df4 <- move_variable(df3, "id", "down")
  expect_equal(names(df4), c("sex", "id", "notes", "sex_copy"))
  # Boundary no-op
  expect_equal(names(move_variable(df4, "sex", "up")), names(df4))
  expect_equal(names(move_variable(df4, "sex_copy", "down")), names(df4))

  # Delete variable
  df5 <- delete_variable(df4, "sex_copy")
  expect_equal(names(df5), c("sex", "id", "notes"))

  # Add row preserves all metadata
  df6 <- add_row(df5, n = 1L)
  expect_equal(nrow(df6), 4L)
  expect_true(is.na(df6$id[4]))
  expect_equal(attr(df6$id, "label"), "Subject ID")
  expect_equal(attr(df6$id, "format.spss"), "F8.0")
  expect_equal(attr(df6$sex, "labels"), c(Male = 1, Female = 2))
  expect_equal(attr(df6$sex, "na_values"), 9)

  # Delete row preserves all metadata
  df7 <- delete_rows(df6, 4L)
  expect_equal(nrow(df7), 3L)
  expect_equal(attr(df7$id, "label"), "Subject ID")
  expect_equal(attr(df7$id, "format.spss"), "F8.0")
  expect_equal(attr(df7$sex, "na_values"), 9)

  # Sort rows ascending & descending preserves all metadata
  df_asc <- sort_rows(df7, "id", decreasing = FALSE)
  expect_equal(as.numeric(df_asc$id), c(1, 2, 3))
  expect_equal(as.numeric(df_asc$sex), c(1, 9, 2))
  expect_equal(attr(df_asc$id, "label"), "Subject ID")
  expect_equal(attr(df_asc$id, "format.spss"), "F8.0")
  expect_equal(attr(df_asc$sex, "labels"), c(Male = 1, Female = 2))
  expect_equal(attr(df_asc$sex, "na_values"), 9)

  df_desc <- sort_rows(df7, "id", decreasing = TRUE)
  expect_equal(as.numeric(df_desc$id), c(3, 2, 1))
})

test_that("preview_type_change reports lost values accurately and set_variable converts cleanly", {
  df <- data.frame(
    raw_num = c("10", "20.5", "bad", NA, "30"),
    raw_dt = c("2024-01-15", "not-a-date", "2024-06-30", NA, "2024-02-30"),
    stringsAsFactors = FALSE
  )

  p_num <- preview_type_change(df, "raw_num", "Numeric")
  expect_true(p_num$changed)
  expect_equal(p_num$n_lost, 1L)

  p_dt <- preview_type_change(df, "raw_dt", "Date")
  expect_true(p_dt$changed)
  expect_equal(p_dt$n_lost, 2L)

  df2 <- set_variable(df, "raw_num", "Type", "Numeric")
  expect_equal(as.numeric(df2$raw_num), c(10, 20.5, NA, NA, 30))
  expect_equal(spss_var_type(df2$raw_num), "Numeric")

  # Undo stack caps at 10
  st <- list()
  for (i in 1:15) {
    st <- push_undo_state(st, i, max_depth = 10L)
  }
  expect_equal(length(st), 10L)
  expect_equal(unlist(st), 6:15)
})

test_that("write_spss saves names that SPSS rejects", {
  f <- tempfile(fileext = ".sav")
  write_spss(data.frame(`Tumor Size` = 1:2, `1st` = 3:4, by = 5:6, check.names = FALSE), f)
  x <- haven::read_sav(f)
  expect_equal(names(x), c("Tumor_Size", "v_1st", "by_"))
  expect_equal(attr(x$Tumor_Size, "label"), "Tumor Size")
})

test_that("value labels are not mistaken for a variable label", {
  df <- data.frame(sex = haven::labelled(c(1, 2), c(Male = 1, Female = 2)))
  expect_identical(variable_table(df)$Label, "")
  expect_null(attr(set_cell(df, 1, 1, 2)$sex, "label", exact = TRUE))
})
