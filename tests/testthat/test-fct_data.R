test_that("clean_credit_data renames columns and keeps 25 in order", {
  df <- make_clean_fixture()
  expect_named(df, creditriskshiny:::credit_columns())
  expect_equal(ncol(df), 25)
  expect_true("pay_1" %in% names(df))
  expect_false("pay_0" %in% names(df))
  expect_type(df$default_next_month, "integer")
  expect_type(df$age, "integer")
  expect_type(df$pay_1, "integer")
})

test_that("clean_credit_data groups undocumented education and marriage codes", {
  df <- make_clean_fixture()
  # education raw codes: 2, 2, 2, 1, 3, 0, 5, 6
  expect_equal(
    df$education,
    c(
      "university", "university", "university", "graduate_school",
      "high_school", "other", "other", "other"
    )
  )
  # marriage raw codes: 1, 2, 2, 1, 1, 0, 3, 2
  expect_equal(
    df$marriage,
    c("married", "single", "single", "married", "married", "other", "other", "single")
  )
  expect_equal(df$sex[c(1, 5)], c("female", "male"))
})

test_that("clean_credit_data turns unknown codes into NA, which validation rejects", {
  raw <- make_raw_fixture()
  raw$SEX[1] <- 9
  df <- clean_credit_data(raw)
  expect_true(is.na(df$sex[1]))
  expect_error(validate_credit_data(df))
})

test_that("clean_credit_data errors when a column is missing", {
  raw <- make_raw_fixture()
  raw$LIMIT_BAL <- NULL
  expect_error(clean_credit_data(raw), "missing columns")
})

test_that("validate_credit_data passes clean data", {
  agent <- validate_credit_data(make_clean_fixture())
  expect_true(pointblank::all_passed(agent))
})

test_that("validate_credit_data fails loudly on broken rules", {
  base <- make_clean_fixture()

  dup <- base
  dup$id[2] <- dup$id[1]
  expect_error(validate_credit_data(dup))

  bad_target <- base
  bad_target$default_next_month[1] <- 2L
  expect_error(validate_credit_data(bad_target))

  bad_age <- base
  bad_age$age[1] <- 150L
  expect_error(validate_credit_data(bad_age))

  bad_limit <- base
  bad_limit$limit_bal[1] <- 0
  expect_error(validate_credit_data(bad_limit))

  extra_col <- base
  extra_col$extra <- 1
  expect_error(validate_credit_data(extra_col))

  # without stopping, the agent reports the failure instead
  agent <- validate_credit_data(bad_age, stop_on_fail = FALSE)
  expect_false(pointblank::all_passed(agent))
})

test_that("check_raw_checksum records, accepts and rejects", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "raw.xls")
  sums <- file.path(dir, "sub", "raw.md5")
  writeLines("original", f)

  first <- check_raw_checksum(f, sums)
  expect_true(file.exists(sums))
  expect_equal(check_raw_checksum(f, sums), first)

  writeLines("changed", f)
  expect_error(check_raw_checksum(f, sums), "has changed")
})

test_that("download_raw_data returns an existing file without downloading", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "raw.xls")
  writeLines("already here", f)
  out <- download_raw_data(
    dest_dir = dir, url = "http://invalid.invalid/x.zip", file_name = "raw.xls"
  )
  expect_equal(out, f)
  expect_equal(readLines(f), "already here")
})

test_that("download_raw_data gives a helpful error when the download fails", {
  dir <- withr::local_tempdir()
  expect_error(
    suppressWarnings(
      download_raw_data(dest_dir = dir, url = "http://invalid.invalid/x.zip", file_name = "raw.xls")
    ),
    "Could not download"
  )
})

test_that("split_credit_data is stratified and reproducible", {
  set.seed(1)
  df <- tibble::tibble(
    id = 1:1000,
    default_next_month = rep(c(0L, 1L), times = c(780, 220))
  )
  s1 <- split_credit_data(df, prop = 0.8, seed = 42)
  s2 <- split_credit_data(df, prop = 0.8, seed = 42)
  train <- rsample::training(s1)
  test <- rsample::testing(s1)
  expect_equal(nrow(train) + nrow(test), 1000)
  expect_equal(nrow(train) / 1000, 0.8, tolerance = 0.01)
  expect_equal(mean(train$default_next_month), 0.22, tolerance = 0.01)
  expect_equal(mean(test$default_next_month), 0.22, tolerance = 0.01)
  expect_identical(rsample::training(s2)$id, train$id)
})

test_that("prepare_model_data makes the event the first factor level", {
  df <- prepare_model_data(make_clean_fixture())
  expect_s3_class(df$default_next_month, "factor")
  expect_equal(levels(df$default_next_month), c("yes", "no"))
  expect_equal(as.character(df$default_next_month[1:3]), c("yes", "yes", "no"))
  # data without a target is returned unchanged
  new <- make_clean_fixture()[, -25]
  expect_identical(prepare_model_data(new), new)
})

test_that("parquet helpers round trip and read_processed reports missing files", {
  dir <- withr::local_tempdir()
  withr::local_envvar(CREDITRISK_ROOT = dir)
  df <- make_clean_fixture()
  path <- write_parquet_file(df, project_path("data", "fixture.parquet"))
  expect_true(file.exists(path))
  expect_equal(read_processed("fixture"), df)
  expect_error(read_processed("nope"), "not found")
})

test_that("predictor_columns excludes id and target", {
  p <- predictor_columns()
  expect_length(p, 23)
  expect_false(any(c("id", "default_next_month") %in% p))
})
