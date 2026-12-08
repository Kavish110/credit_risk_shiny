test_that("performance curves and calibration bins are consistent", {
  preds <- make_test_app_data()$test_preds
  curves <- performance_curves(preds, n = 50)
  expect_lte(nrow(curves$roc), 50)
  expect_equal(curves$roc_auc, yardstick::roc_auc_vec(preds$default_next_month, preds$.pred_yes))
  expect_equal(curves$base_rate, mean(preds$default_next_month == "yes"))
  bins <- calibration_bins(preds, bins = 5)
  expect_equal(nrow(bins), 5)
  expect_equal(sum(bins$n), nrow(preds))
  expect_true(all(bins$lower <= bins$observed & bins$observed <= bins$upper))
})

test_that("plotly builders return plotly objects", {
  preds <- make_test_app_data()$test_preds
  curves <- performance_curves(preds)
  cc <- cost_curve(preds$default_next_month, preds$.pred_yes, 5)
  plots <- list(
    plot_roc_plotly(curves),
    plot_pr_plotly(curves, dark = TRUE),
    plot_calibration_plotly(calibration_bins(preds)),
    plot_cost_plotly(cc, recommended = 0.2, chosen = 0.3),
    plot_segment_plotly(default_rate_by(preds, "sex"), "Sex", overall = 0.2),
    plot_segment_plotly(default_rate_by(preds, "education"), "Education", overall = 0.2)
  )
  for (p in plots) {
    expect_s3_class(p, "plotly")
    expect_no_error(plotly::plotly_build(p))
  }
})
