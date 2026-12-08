test_that("default_rate_by summarises integer and factor targets the same way", {
  df <- make_clean_fixture()
  r_int <- default_rate_by(df, "sex")
  r_fct <- default_rate_by(prepare_model_data(df), "sex")
  expect_equal(r_int, r_fct)
  expect_named(r_int, c("segment", "n", "defaults", "default_rate"))
  expect_equal(sum(r_int$n), nrow(df))
  female <- r_int[r_int$segment == "female", ]
  expect_equal(female$default_rate, mean(df$default_next_month[df$sex == "female"]))
})

test_that("default_rate_by errors on unknown columns", {
  expect_error(default_rate_by(make_clean_fixture(), "nope"), "not found")
})

test_that("plot_default_rate returns a ggplot and hides small segments", {
  df <- make_clean_fixture()
  p <- plot_default_rate(df, "education", "Education")
  expect_s3_class(p, "ggplot")
  expect_no_error(ggplot2::ggplot_build(p))
  p_small <- plot_default_rate(df, "education", min_n = 2)
  expect_match(p_small$labels$caption, "hidden")
  expect_lt(nrow(p_small$data), nrow(p$data))
})

test_that("plot_numeric_by_target works on linear and log scales", {
  df <- make_clean_fixture()
  expect_s3_class(plot_numeric_by_target(df, "age"), "ggplot")
  p <- plot_numeric_by_target(prepare_model_data(df), "bill_amt1", log_scale = TRUE)
  expect_no_error(suppressWarnings(ggplot2::ggplot_build(p)))
  expect_setequal(levels(p$data$outcome), c("No default", "Default"))
})

test_that("plot_correlation builds a full grid of tiles", {
  df <- make_clean_fixture()
  cols <- c("limit_bal", "age", "pay_amt1")
  p <- plot_correlation(df, cols)
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), length(cols)^2)
  expect_equal(p$data$r[p$data$x == p$data$y], rep(1, 3))
})

test_that("fmt_pct formats proportions and missing values", {
  expect_equal(fmt_pct(c(0.2212, NA, 1)), c("22.1%", "-", "100.0%"))
  expect_equal(fmt_pct(0.5, digits = 0), "50%")
})

test_that("theme and palette are well formed", {
  expect_s3_class(theme_credit(), "theme")
  pal <- credit_palette()
  expect_true(all(c("no", "yes", "diverging") %in% names(pal)))
})
