# Data loading, cleaning and validation for the UCI "Default of Credit Card
# Clients" dataset (Yeh & Lien, 2009). Everything here is a small pure function
# so the targets pipeline and the tests can call it directly.

# Column names after janitor::clean_names() and the renames in
# clean_credit_data(), in file order.
credit_columns <- function() {
  c(
    "id", "limit_bal", "sex", "education", "marriage", "age",
    paste0("pay_", 1:6),
    paste0("bill_amt", 1:6),
    paste0("pay_amt", 1:6),
    "default_next_month"
  )
}

#' Names of the model predictors
#'
#' All columns except the client id and the target.
#'
#' @return Character vector of predictor column names.
#' @export
predictor_columns <- function() {
  setdiff(credit_columns(), c("id", "default_next_month"))
}

#' Allowed category labels after cleaning
#'
#' @return Named list of allowed values for `sex`, `education`, `marriage`.
#' @export
category_levels <- function() {
  list(
    sex = c("male", "female"),
    education = c("graduate_school", "university", "high_school", "other"),
    marriage = c("married", "single", "other")
  )
}

#' Download the raw dataset
#'
#' Downloads the UCI zip archive and extracts the `.xls` file into `dest_dir`.
#' If the file is already there, nothing is downloaded and the existing file is
#' left untouched (files in `data_raw/` are never modified).
#'
#' @param dest_dir Folder for the raw file, normally `data_raw/`.
#' @param url Download URL of the zip archive.
#' @param file_name Name of the `.xls` file inside the archive.
#'
#' @return Path to the raw `.xls` file.
#' @export
download_raw_data <- function(dest_dir = project_path("data_raw"),
                              url = project_config("data")$url,
                              file_name = project_config("data")$raw_file) {
  dest_file <- file.path(dest_dir, file_name)
  if (file.exists(dest_file)) {
    return(dest_file)
  }
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  zip_file <- tempfile(fileext = ".zip")
  on.exit(unlink(zip_file), add = TRUE)
  status <- tryCatch(
    utils::download.file(url, zip_file, mode = "wb", quiet = TRUE),
    error = function(e) e
  )
  if (inherits(status, "error") || !identical(status, 0L)) {
    rlang::abort(c(
      "Could not download the raw dataset.",
      i = paste0("Download it manually from ", url),
      i = paste0("and place '", file_name, "' in ", dest_dir)
    ))
  }
  utils::unzip(zip_file, files = file_name, exdir = dest_dir)
  if (!file.exists(dest_file)) {
    rlang::abort(paste0("'", file_name, "' was not found inside the downloaded archive."))
  }
  dest_file
}

#' Check a raw file against its recorded checksum
#'
#' On the first run the MD5 checksum is written to `checksum_file`. On later
#' runs a mismatch stops with an error, so a silently changed raw file is never
#' used without someone noticing.
#'
#' @param path Raw data file.
#' @param checksum_file Text file holding `<md5>  <file name>`.
#'
#' @return The checksum (invisibly).
#' @export
check_raw_checksum <- function(path, checksum_file) {
  current <- unname(tools::md5sum(path))
  dir.create(dirname(checksum_file), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(checksum_file)) {
    writeLines(paste0(current, "  ", basename(path)), checksum_file)
    return(invisible(current))
  }
  recorded <- strsplit(readLines(checksum_file, n = 1L, warn = FALSE), "\\s+")[[1]][1]
  if (!identical(recorded, current)) {
    rlang::abort(c(
      "The raw data file has changed since its checksum was recorded.",
      x = paste0("recorded: ", recorded),
      x = paste0("current:  ", current),
      i = paste0("If the change is intended, delete ", checksum_file, " and rerun.")
    ))
  }
  invisible(current)
}

#' Read the raw spreadsheet
#'
#' The `.xls` file has an extra first row (`X1`, `X2`, ...) above the real
#' header, so it is skipped.
#'
#' @param path Path to the raw `.xls` file.
#'
#' @return A tibble with the original column names.
#' @export
read_raw_data <- function(path) {
  readxl::read_excel(path, skip = 1)
}

#' Clean the raw credit data
#'
#' Decisions, each made to keep the data honest rather than to tune results:
#' * Column names are converted to snake_case with janitor.
#' * The target `default payment next month` is renamed `default_next_month`.
#' * `pay_0` is renamed `pay_1`: the repayment status columns are numbered
#'   0, 2, 3, ..., 6 in the source while the bill and payment columns run 1 to
#'   6. All three refer to the same month (September 2005), so `pay_1` lines
#'   them up.
#' * `sex`: documented codes 1 = male, 2 = female.
#' * `education`: documented codes are 1 = graduate school, 2 = university,
#'   3 = high school, 4 = others. Codes 5 and 6 are both documented as
#'   "unknown" and code 0 is not documented at all. Together they cover about
#'   1.5 percent of clients, too few to model separately, so 0, 4, 5 and 6 are
#'   grouped as "other".
#' * `marriage`: documented codes are 1 = married, 2 = single, 3 = others.
#'   Code 0 is undocumented (54 clients) and is grouped with 3 as "other".
#' * `pay_1` to `pay_6`: the documentation gives -1 = paid duly and 1 to 9 =
#'   months of delay. The data also contains -2 and 0, which are undocumented;
#'   the common reading is -2 = no balance to pay and 0 = revolving credit with
#'   the minimum paid. They are kept as numbers (not recoded) and the
#'   engineered feature `n_months_delayed` only counts values >= 1.
#' * Negative bill amounts (credit balances) are valid and kept.
#'
#' @param raw Tibble from [read_raw_data()].
#'
#' Unknown codes become `NA` and are then caught by [validate_credit_data()].
#'
#' @return A tibble with 25 columns: `id`, 23 predictors and the 0/1 integer
#'   target `default_next_month`.
#' @export
clean_credit_data <- function(raw) {
  lv <- category_levels()
  df <- janitor::clean_names(raw)
  df <- dplyr::rename(
    df,
    default_next_month = "default_payment_next_month",
    pay_1 = "pay_0"
  )
  missing_cols <- setdiff(credit_columns(), names(df))
  if (length(missing_cols) > 0) {
    rlang::abort(paste0("Raw data is missing columns: ", paste(missing_cols, collapse = ", ")))
  }
  df <- dplyr::mutate(
    df,
    dplyr::across(dplyr::everything(), as.numeric),
    id = as.integer(.data$id),
    age = as.integer(.data$age),
    dplyr::across(dplyr::starts_with("pay_") & !dplyr::starts_with("pay_amt"), as.integer),
    default_next_month = as.integer(.data$default_next_month),
    sex = dplyr::recode_values(.data$sex, 1 ~ "male", 2 ~ "female"),
    education = dplyr::recode_values(
      .data$education,
      1 ~ "graduate_school",
      2 ~ "university",
      3 ~ "high_school",
      c(0, 4, 5, 6) ~ "other"
    ),
    marriage = dplyr::recode_values(
      .data$marriage,
      1 ~ "married",
      2 ~ "single",
      c(0, 3) ~ "other"
    )
  )
  dplyr::select(df, dplyr::all_of(credit_columns()))
}

#' Build the pointblank validation agent for cleaned data
#'
#' Rules: expected column count, unique ids, no missing values, target in
#' 0 or 1, age between 18 and 100, positive credit limit, known category
#' labels, repayment status between -2 and 9, payments not negative. A single
#' failing row marks a rule as failed (`stop_at = 1`) and the function aborts
#' with a list of the failed rules.
#'
#' @param df Cleaned data from [clean_credit_data()].
#' @param stop_on_fail If `TRUE` (default), abort when any rule fails. If
#'   `FALSE`, return the agent so the failures can be inspected or reported.
#'
#' @return An interrogated `ptblank_agent`.
#' @export
validate_credit_data <- function(df, stop_on_fail = TRUE) {
  lv <- category_levels()
  actions <- pointblank::action_levels(stop_at = 1)
  pay_cols <- paste0("pay_", 1:6)
  agent <- pointblank::create_agent(
    tbl = df,
    tbl_name = "credit_clean",
    label = "Cleaned UCI credit default data",
    actions = actions
  )
  agent <- agent |>
    pointblank::col_count_match(
      count = length(credit_columns()), label = "expected column count"
    ) |>
    pointblank::col_exists(columns = credit_columns(), label = "expected columns present") |>
    pointblank::rows_distinct(columns = "id", label = "no duplicate ids") |>
    pointblank::col_vals_not_null(columns = dplyr::everything(), label = "no missing values") |>
    pointblank::col_vals_in_set(
      columns = "default_next_month", set = c(0, 1), label = "target is 0 or 1"
    ) |>
    pointblank::col_vals_between(
      columns = "age", left = 18, right = 100, label = "age 18 to 100"
    ) |>
    pointblank::col_vals_gt(columns = "limit_bal", value = 0, label = "credit limit positive") |>
    pointblank::col_vals_in_set(columns = "sex", set = lv$sex, label = "known sex labels") |>
    pointblank::col_vals_in_set(
      columns = "education", set = lv$education, label = "known education labels"
    ) |>
    pointblank::col_vals_in_set(
      columns = "marriage", set = lv$marriage, label = "known marriage labels"
    ) |>
    pointblank::col_vals_between(
      columns = dplyr::all_of(pay_cols), left = -2, right = 9,
      label = "repayment status -2 to 9"
    ) |>
    pointblank::col_vals_gte(
      columns = dplyr::starts_with("pay_amt"), value = 0,
      label = "payments not negative"
    )
  agent <- pointblank::interrogate(agent, progress = FALSE)
  if (stop_on_fail && !pointblank::all_passed(agent)) {
    vs <- agent$validation_set
    failed <- !vs$all_passed | vs$eval_error
    msgs <- paste0(vs$label[failed], " (", vs$n_failed[failed], " failing rows)")
    rlang::abort(c("Data validation failed.", stats::setNames(msgs, rep("x", length(msgs)))))
  }
  agent
}

#' Split data into training and test sets
#'
#' 80/20 split stratified on the target with a fixed seed. The test set is not
#' used again until final evaluation.
#'
#' @param df Cleaned data.
#' @param prop Proportion for training.
#' @param seed Random seed.
#'
#' @return An `rsplit` object.
#' @export
split_credit_data <- function(df,
                              prop = project_config("modeling")$train_prop,
                              seed = project_seed("split")) {
  set.seed(seed)
  rsample::initial_split(df, prop = prop, strata = "default_next_month")
}

#' Prepare data for modeling
#'
#' Converts the 0/1 target into a factor with the event ("yes" = default)
#' as the first level, which is the yardstick default.
#'
#' @param df Cleaned data (target may be absent, as for new clients).
#'
#' @return The data with a factor target.
#' @export
prepare_model_data <- function(df) {
  if ("default_next_month" %in% names(df)) {
    df$default_next_month <- factor(
      ifelse(df$default_next_month == 1, "yes", "no"),
      levels = c("yes", "no")
    )
  }
  df
}

#' Write a data frame to parquet, creating the folder if needed
#'
#' @param df Data frame.
#' @param path Output path.
#'
#' @return `path`, so targets can track the file.
#' @export
write_parquet_file <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(df, path)
  path
}

#' Read a processed parquet file from `data/`
#'
#' @param name File name without extension, for example `"train"`.
#'
#' @return A tibble.
#' @export
read_processed <- function(name) {
  path <- project_path("data", paste0(name, ".parquet"))
  if (!file.exists(path)) {
    rlang::abort(c(
      paste0("Processed data file not found: ", path),
      i = "Run targets::tar_make() to build it."
    ))
  }
  tibble::as_tibble(arrow::read_parquet(path))
}

#' Export the validation report to HTML
#'
#' @param agent An interrogated agent from [validate_credit_data()].
#' @param path Output HTML file.
#'
#' @return `path`, so targets can track the file.
#' @export
export_validation_report <- function(agent, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  pointblank::export_report(agent, filename = basename(path), path = dirname(path), quiet = TRUE)
  path
}
