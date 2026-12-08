test_that("overview server renders the headline numbers", {
  app_data <- make_test_app_data()
  testServer(mod_overview_server, args = list(app_data = app_data), {
    expect_equal(output$default_rate, fmt_pct(mean(app_data$train$default_next_month)))
    expect_equal(output$n_clients, "500")
    expect_equal(output$best_model, "Logistic regression")
    expect_equal(output$test_auc, "0.740")
    expect_match(output$test_auc_note, "0.750")
    expect_equal(output$threshold, "0.25")
    expect_match(output$split_note, "Training: 400 clients")
    expect_true(nzchar(output$comparison))
  })
})

test_that("overview helpers format the comparison table", {
  meta <- make_test_app_data()$metadata
  tab <- comparison_display(meta$model_comparison)
  expect_named(tab, c("Model", "ROC AUC", "PR AUC", "Brier score", "Best settings"))
  expect_equal(tab$`ROC AUC`, "0.750 ± 0.010")
  expect_equal(model_display_name("xgboost"), "XGBoost")
  expect_s3_class(mod_overview_ui("x"), "shiny.tag.list")
})
