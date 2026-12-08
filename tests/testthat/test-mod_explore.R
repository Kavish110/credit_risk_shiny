test_that("explore helpers derive segments and filter clients", {
  df <- add_explore_columns(make_synthetic_clean(100))
  expect_true(all(c("age_band", "limit_quintile", "months_delayed") %in% names(df)))
  expect_equal(levels(df$months_delayed), as.character(0:6))
  expect_equal(nrow(filter_clients(df)), 100)
  f <- filter_clients(df, sex = "female", age = c(30, 50), pay_1 = c("1", "2"))
  expect_true(all(f$sex == "female" & f$age >= 30 & f$age <= 50 & f$pay_1 %in% 1:2))
  expect_equal(nrow(filter_clients(df, limit = c(-2, -1))), 0)
  expect_s3_class(mod_explore_ui("x"), "shiny.tag")
})

test_that("explore server filters, summarises and plots", {
  app_data <- make_test_app_data()
  lv <- category_levels()
  testServer(mod_explore_server, args = list(app_data = app_data), {
    session$setInputs(
      sex = lv$sex, education = lv$education, marriage = lv$marriage,
      age = c(18, 80), limit = c(0, 1e6), pay_1 = NULL, segment = "pay_1"
    )
    expect_equal(output$n_selected, "400")
    expect_true(nzchar(output$segment_plot))
    expect_true(nzchar(output$table))
    expect_match(output$table_note, "400 matching clients")

    session$setInputs(sex = "female")
    filtered <- session$returned()
    expect_true(all(filtered$sex == "female"))
    expect_equal(output$n_selected, format(sum(app_data$train$sex == "female")))
    expect_equal(output$rate_selected, fmt_pct(mean(filtered$default_next_month)))

    session$setInputs(segment = "limit_quintile")
    expect_true(nzchar(output$segment_plot))

    # no matching clients: friendly message instead of an error
    session$setInputs(age = c(18, 19), limit = c(0, 10))
    expect_equal(output$n_selected, "0")
    expect_equal(output$rate_selected, "-")
    expect_equal(output$limit_selected, "-")
    expect_error(output$segment_plot, "No clients match")

    session$setInputs(reset = 1)
  })
})

test_that("the table note mentions truncation for many rows", {
  app_data <- make_test_app_data()
  lv <- category_levels()
  testServer(mod_explore_server, args = list(app_data = app_data, max_table_rows = 10), {
    session$setInputs(
      sex = lv$sex, education = lv$education, marriage = lv$marriage,
      age = c(18, 80), limit = c(0, 1e6), segment = "sex"
    )
    expect_match(output$table_note, "Showing the first 10 of 400")
  })
})
