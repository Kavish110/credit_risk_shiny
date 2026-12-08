fixture_path <- function(name) {
  testthat::test_path("..", "shinytest2", "fixtures", name)
}

test_that("the template passes the checks", {
  res <- check_scoring_data(scoring_template())
  expect_true(res$ok)
  expect_length(res$errors, 0)
  expect_equal(nrow(res$data), 2)
  expect_type(res$data$pay_1, "integer")
})

test_that("good fixture file reads and passes", {
  up <- read_upload(fixture_path("batch_good.csv"))
  expect_null(up$error)
  res <- check_scoring_data(up$data)
  expect_true(res$ok)
  expect_equal(res$data$id, 1:4)
})

test_that("malformed fixture lists the missing column first", {
  up <- read_upload(fixture_path("batch_malformed.csv"))
  res <- check_scoring_data(up$data)
  expect_false(res$ok)
  expect_match(res$errors, "Missing required column\\(s\\): pay_amt6")
  expect_null(res$data)
})

test_that("type, range, category and missing value problems are all reported", {
  df <- scoring_template()
  df$age <- c("thirty", "45")
  df$limit_bal[2] <- -5
  df$education[2] <- "phd"
  df$pay_1[1] <- 1.5
  df$bill_amt3[2] <- NA
  res <- check_scoring_data(df)
  expect_false(res$ok)
  expect_true(any(grepl("'age' must be a number \\(rows 1\\)", res$errors)))
  expect_true(any(grepl("'limit_bal' must be between", res$errors)))
  expect_true(any(grepl("'education' must be one of", res$errors)))
  expect_true(any(grepl("'pay_1' must be a whole number", res$errors)))
  expect_true(any(grepl("missing \\(rows 2\\)", res$errors)))
})

test_that("original UCI names and numeric codes are accepted", {
  df <- scoring_template()
  names(df)[names(df) == "pay_1"] <- "PAY_0"
  names(df) <- toupper(names(df))
  df$SEX <- c(2, 1)
  df$EDUCATION <- c(2, 5)
  df$MARRIAGE <- c(0, 1)
  res <- check_scoring_data(df)
  expect_true(res$ok)
  expect_equal(res$data$sex, c("female", "male"))
  expect_equal(res$data$education, c("university", "other"))
  expect_equal(res$data$marriage, c("other", "married"))
  expect_true("pay_1" %in% names(res$data))
})

test_that("empty and oversized inputs are rejected", {
  expect_false(check_scoring_data(scoring_template()[0, ])$ok)
  expect_match(check_scoring_data(scoring_template(), max_rows = 1)$errors, "limit is 1")
  expect_false(check_scoring_data(NULL)$ok)
})

test_that("ids are added when missing and long lists of rows are shortened", {
  df <- scoring_template()
  df$id <- NULL
  expect_equal(check_scoring_data(df)$data$id, 1:2)
  big <- scoring_template()[rep(1:2, 5), ]
  big$age <- 5L
  err <- check_scoring_data(big, max_examples = 3)$errors
  expect_match(err, "rows 1, 2, 3 and 7 more")
})

test_that("read_upload reports unreadable files", {
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines("just one column\nvalue", f)
  expect_match(read_upload(f)$error, "does not look like")
  expect_match(read_upload(tempfile())$error, "could not be read")
})

test_that("standardise_names keeps an existing pay_1", {
  df <- data.frame(PAY_0 = 1, PAY_1 = 2)
  expect_named(standardise_names(df), c("pay_0", "pay_1"))
})
