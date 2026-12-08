# Input checks for scoring new clients (single form and batch CSV upload).
# Kept as pure functions so they can be unit tested without Shiny.

#' Value ranges accepted for scoring
#'
#' @return A named list of `c(min, max)` ranges for numeric inputs.
#' @export
scoring_ranges <- function() {
  money_max <- 1e7
  c(
    list(limit_bal = c(1, money_max), age = c(18, 100)),
    stats::setNames(rep(list(c(-2, 9)), 6), paste0("pay_", 1:6)),
    stats::setNames(rep(list(c(-money_max, money_max)), 6), paste0("bill_amt", 1:6)),
    stats::setNames(rep(list(c(0, money_max)), 6), paste0("pay_amt", 1:6))
  )
}

# Codes used in the original UCI file, so a batch file in the raw format can
# be scored too.
category_codes <- function() {
  list(
    sex = c("1" = "male", "2" = "female"),
    education = c(
      "0" = "other", "1" = "graduate_school", "2" = "university",
      "3" = "high_school", "4" = "other", "5" = "other", "6" = "other"
    ),
    marriage = c("0" = "other", "1" = "married", "2" = "single", "3" = "other")
  )
}

#' Standardise column names of an uploaded file
#'
#' Applies the same naming as the training data: snake_case via janitor,
#' `pay_0` becomes `pay_1`, and `default_payment_next_month` becomes
#' `default_next_month`.
#'
#' @param df Data frame.
#'
#' @return `df` with standardised names.
#' @export
standardise_names <- function(df) {
  df <- janitor::clean_names(df)
  renames <- c(pay_0 = "pay_1", default_payment_next_month = "default_next_month")
  hit <- names(df) %in% names(renames) & !(renames[names(df)] %in% names(df))
  names(df)[hit] <- renames[names(df)[hit]]
  df
}

#' Check data before scoring
#'
#' Checks, in order: there is at least one row and not too many, every
#' predictor column is present, numeric columns are numbers, repayment
#' statuses are whole numbers, values are in range, categories are known
#' (labels like `"female"` or the original numeric codes), and nothing is
#' missing. All problems are collected so the user can fix them in one go.
#'
#' @param df Data frame (from an uploaded CSV or the single client form).
#' @param max_rows Maximum number of rows accepted.
#' @param max_examples Number of offending row numbers listed per problem.
#'
#' @return A list with `ok` (logical), `errors` (character vector of
#'   user-facing messages) and `data` (the cleaned data with an `id` column,
#'   or `NULL` when there are errors).
#' @export
check_scoring_data <- function(df, max_rows = 50000, max_examples = 5) {
  errors <- character()
  fail <- function(errors) list(ok = FALSE, errors = errors, data = NULL)
  rows_text <- function(idx) {
    shown <- utils::head(idx, max_examples)
    extra <- length(idx) - max_examples
    more <- if (extra > 0) sprintf(" and %d more", extra) else ""
    paste0("rows ", paste(shown, collapse = ", "), more)
  }

  if (!is.data.frame(df) || nrow(df) == 0) {
    return(fail("The file has no data rows."))
  }
  if (nrow(df) > max_rows) {
    return(fail(sprintf(
      "The file has %s rows; the limit is %s.",
      format(nrow(df), big.mark = ","), format(max_rows, big.mark = ",")
    )))
  }
  df <- standardise_names(tibble::as_tibble(df))
  missing_cols <- setdiff(predictor_columns(), names(df))
  if (length(missing_cols) > 0) {
    return(fail(paste0(
      "Missing required column(s): ", paste(missing_cols, collapse = ", "),
      ". Download the template to see the expected columns."
    )))
  }

  ranges <- scoring_ranges()
  for (col in names(ranges)) {
    raw <- df[[col]]
    num <- suppressWarnings(as.numeric(as.character(raw)))
    bad_type <- which(!is.na(raw) & as.character(raw) != "" & is.na(num))
    if (length(bad_type) > 0) {
      errors <- c(errors, sprintf("'%s' must be a number (%s).", col, rows_text(bad_type)))
      next
    }
    df[[col]] <- num
    if (startsWith(col, "pay_") && !startsWith(col, "pay_amt")) {
      not_whole <- which(!is.na(num) & num != round(num))
      if (length(not_whole) > 0) {
        errors <- c(errors, sprintf("'%s' must be a whole number (%s).", col, rows_text(not_whole)))
      }
    }
    out <- which(!is.na(num) & (num < ranges[[col]][1] | num > ranges[[col]][2]))
    if (length(out) > 0) {
      errors <- c(errors, sprintf(
        "'%s' must be between %s and %s (%s).",
        col, format(ranges[[col]][1], big.mark = ",", scientific = FALSE),
        format(ranges[[col]][2], big.mark = ",", scientific = FALSE), rows_text(out)
      ))
    }
  }

  levels_ok <- category_levels()
  codes <- category_codes()
  for (col in names(levels_ok)) {
    x <- trimws(tolower(as.character(df[[col]])))
    coded <- x %in% names(codes[[col]])
    x[coded] <- codes[[col]][x[coded]]
    bad <- which(!is.na(x) & x != "" & !x %in% levels_ok[[col]])
    if (length(bad) > 0) {
      errors <- c(errors, sprintf(
        "'%s' must be one of %s (%s).",
        col, paste(levels_ok[[col]], collapse = ", "), rows_text(bad)
      ))
    }
    x[x == ""] <- NA
    df[[col]] <- x
  }

  na_rows <- which(!stats::complete.cases(df[predictor_columns()]))
  if (length(na_rows) > 0) {
    errors <- c(errors, sprintf("Some required values are missing (%s).", rows_text(na_rows)))
  }
  if (length(errors) > 0) {
    return(fail(errors))
  }

  if (!"id" %in% names(df)) {
    df$id <- seq_len(nrow(df))
  }
  int_cols <- c("age", paste0("pay_", 1:6))
  df[int_cols] <- lapply(df[int_cols], as.integer)
  list(ok = TRUE, errors = character(), data = df)
}

#' Read an uploaded CSV safely
#'
#' @param path File path.
#'
#' @return A list with `data` (data frame or `NULL`) and `error` (message or
#'   `NULL`).
#' @export
read_upload <- function(path) {
  out <- tryCatch(
    {
      df <- suppressWarnings(utils::read.csv(
        path,
        check.names = FALSE, stringsAsFactors = FALSE, strip.white = TRUE
      ))
      list(data = df, error = NULL)
    },
    error = function(e) list(data = NULL, error = "The file could not be read as a CSV file.")
  )
  if (is.null(out$error) && ncol(out$data) < 2) {
    out <- list(data = NULL, error = "The file does not look like a comma separated CSV file.")
  }
  out
}

#' Score a checked batch
#'
#' @param bundle Model bundle from [load_model_bundle()].
#' @param data Checked data (`check_scoring_data()$data`).
#' @param threshold Decision threshold.
#'
#' @return A tibble with the id, the predictors, the probability of default
#'   and the decision.
#' @export
score_batch <- function(bundle, data, threshold = bundle$metadata$threshold) {
  scored <- score_clients(bundle, data, threshold = threshold)
  tibble::tibble(
    id = data$id,
    probability_default = round(scored$.pred_yes, 4),
    decision = ifelse(scored$.pred_class == "yes", "flag for review", "approve"),
    data[predictor_columns()]
  )
}

#' Template for batch scoring
#'
#' @param n Number of example rows.
#'
#' @return A data frame with the expected columns and example values.
#' @export
scoring_template <- function(n = 2) {
  ex <- tibble::tibble(
    id = 1:2,
    limit_bal = c(50000, 200000),
    sex = c("female", "male"),
    education = c("university", "graduate_school"),
    marriage = c("single", "married"),
    age = c(28L, 45L),
    pay_1 = c(2L, -1L), pay_2 = c(2L, -1L), pay_3 = c(0L, -1L),
    pay_4 = c(0L, -1L), pay_5 = c(0L, -2L), pay_6 = c(0L, -2L),
    bill_amt1 = c(48000, 3200), bill_amt2 = c(47000, 2100), bill_amt3 = c(46000, 0),
    bill_amt4 = c(30000, 0), bill_amt5 = c(29000, 0), bill_amt6 = c(28000, 0),
    pay_amt1 = c(0, 3200), pay_amt2 = c(1500, 2100), pay_amt3 = c(1500, 0),
    pay_amt4 = c(1000, 0), pay_amt5 = c(1000, 0), pay_amt6 = c(1000, 0)
  )
  utils::head(ex, n)
}
