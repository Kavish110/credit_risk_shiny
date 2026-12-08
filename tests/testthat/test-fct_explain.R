test_that("feature_label gives readable names and passes unknown names through", {
  expect_equal(feature_label(c("pay_1", "bill_amt6", "limit_bal")), c(
    "Repayment status (Sep)", "Bill amount (Apr)", "Credit limit"
  ))
  expect_equal(feature_label("util_latest"), "util_latest")
})

test_that("calibrated_predict_function returns probabilities", {
  bundle <- make_test_bundle()
  f <- calibrated_predict_function(NULL)
  p <- f(bundle$model$model, scoring_template(2))
  expect_length(p, 2)
  expect_true(all(p > 0 & p < 1))
})

test_that("build_explainer samples reference data and uses calibrated predictions", {
  ex <- make_test_explainer()
  expect_s3_class(ex, "explainer")
  expect_equal(nrow(ex$data), 200)
  expect_named(ex$data, predictor_columns())
  expect_true(all(ex$y %in% c(0, 1)))
})

test_that("variable importance is computed, sorted and plotted", {
  imp <- compute_variable_importance(make_test_explainer(), B = 2, N = 150, seed = 1)
  expect_named(imp, c("variable", "label", "mean_loss", "min_loss", "max_loss"))
  expect_setequal(imp$variable, predictor_columns())
  expect_false(is.unsorted(rev(imp$mean_loss)))
  expect_true(all(imp$min_loss <= imp$mean_loss & imp$mean_loss <= imp$max_loss))
  # the synthetic outcome depends on credit limit and repayment status (the
  # six status columns are near copies, so importance is shared among them)
  expect_true(top_features(imp, 1) %in% c("limit_bal", paste0("pay_", 1:6)))
  expect_length(top_features(imp, 5), 5)
  p <- plot_variable_importance(imp, top_n = 8)
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 8)
  expect_no_error(ggplot2::ggplot_build(p))
})

test_that("partial dependence handles numeric and categorical variables", {
  pdp <- compute_partial_dependence(
    make_test_explainer(), c("pay_1", "limit_bal", "sex"),
    N = 50, grid_points = 10, seed = 1
  )
  expect_setequal(unique(pdp$variable), c("pay_1", "limit_bal", "sex"))
  expect_true(all(is.na(pdp$x_num[pdp$variable == "sex"])))
  expect_false(anyNA(pdp$x_num[pdp$variable == "limit_bal"]))
  expect_true(all(pdp$yhat > 0 & pdp$yhat < 1))
  # risk rises with lateness in the synthetic data
  pay <- pdp[pdp$variable == "pay_1", ]
  expect_gt(pay$yhat[which.max(pay$x_num)], pay$yhat[which.min(pay$x_num)])

  for (v in c("pay_1", "limit_bal", "sex")) {
    p <- plot_partial_dependence(pdp, v)
    expect_s3_class(p, "ggplot")
    expect_no_error(ggplot2::ggplot_build(p))
  }
  expect_error(plot_partial_dependence(pdp, "age"), "No partial dependence")
})

test_that("local explanations add up and plot", {
  ex <- make_test_explainer()
  client <- scoring_template(1)
  bd <- explain_client(ex, client, type = "break_down")
  expect_equal(bd$variable[1], "intercept")
  expect_equal(bd$variable[nrow(bd)], "prediction")
  parts <- bd$contribution[!bd$variable %in% c("intercept", "prediction")]
  expect_equal(bd$contribution[1] + sum(parts), bd$contribution[nrow(bd)], tolerance = 1e-6)
  pred <- calibrated_predict_function(NULL)(make_test_bundle()$model$model, client)
  expect_equal(bd$contribution[nrow(bd)], pred, tolerance = 1e-6)

  p <- plot_client_explanation(bd, top_n = 5)
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 6) # 5 variables + "Other variables"
  expect_match(p$labels$caption, "This client")

  shap <- explain_client(ex, client, type = "shap", B = 2)
  expect_equal(shap$variable[c(1, nrow(shap))], c("intercept", "prediction"))
  expect_s3_class(plot_client_explanation(shap), "ggplot")

  expect_error(explain_client(ex, scoring_template(2)), "Exactly one client")
})

test_that("theme_mode switches colours", {
  expect_s3_class(theme_mode(TRUE), "theme")
  expect_false(identical(theme_mode(TRUE), theme_mode(FALSE)))
})
