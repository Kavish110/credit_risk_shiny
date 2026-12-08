# A small fitted model bundle (same shape as load_model_bundle() returns),
# built once per test run and reused.
test_bundle_cache <- new.env(parent = emptyenv())

make_test_bundle <- function() {
  if (!is.null(test_bundle_cache$bundle)) {
    return(test_bundle_cache$bundle)
  }
  train <- prepare_model_data(make_synthetic_clean(400))
  wf <- workflows::workflow(
    credit_recipe(train, "linear"),
    parsnip::set_engine(parsnip::logistic_reg(penalty = 0.01, mixture = 0.5), "glmnet")
  )
  fitted <- generics::fit(wf, data = train)
  bundle <- list(
    model = list(model = fitted),
    calibrator = NULL,
    metadata = list(
      best_model = "glmnet", threshold = 0.25, cost_ratio = 5, calibration = "none",
      cv_metrics = list(roc_auc = 0.75), test_metrics = list(roc_auc = 0.74),
      n_train = 400L, n_test = 100L, trained_at = "2026-01-01 00:00:00 UTC",
      model_comparison = list(list(
        model = "glmnet", n_configs = 1L, roc_auc = 0.75, roc_auc_se = 0.01,
        pr_auc = 0.5, pr_auc_se = 0.01, brier = 0.15, brier_se = 0.001,
        best_params = "penalty = 0.01"
      ))
    )
  )
  test_bundle_cache$bundle <- bundle
  test_bundle_cache$train <- make_synthetic_clean(400)
  bundle
}

make_test_explainer <- function() {
  if (is.null(test_bundle_cache$explainer)) {
    bundle <- make_test_bundle()
    test_bundle_cache$explainer <- build_explainer(
      bundle, test_bundle_cache$train,
      n = 200, seed = 1
    )
  }
  test_bundle_cache$explainer
}

# Synthetic stand-in for load_app_data(), so module tests run without the
# pipeline's artefacts.
make_test_app_data <- function() {
  if (!is.null(test_bundle_cache$app_data)) {
    return(test_bundle_cache$app_data)
  }
  bundle <- make_test_bundle()
  train <- test_bundle_cache$train
  test <- make_synthetic_clean(200, seed = 99)
  test$id <- test$id + 1000L
  to_preds <- function(df) {
    p <- score_clients(bundle, df)
    tibble::tibble(
      id = df$id,
      default_next_month = factor(ifelse(df$default_next_month == 1, "yes", "no"), c("yes", "no")),
      .pred_yes = p$.pred_yes,
      .pred_yes_raw = p$.pred_yes_raw,
      sex = df$sex, education = df$education, marriage = df$marriage,
      age = df$age, age_band = age_band(df$age), limit_bal = df$limit_bal
    )
  }
  explainer <- make_test_explainer()
  app_data <- list(
    train = train,
    oof_preds = to_preds(train),
    test_preds = to_preds(test),
    importance = compute_variable_importance(explainer, B = 2, N = 100, seed = 1),
    pdp = compute_partial_dependence(
      explainer, predictor_columns(),
      N = 30, grid_points = 5, seed = 1
    ),
    bundle = bundle,
    explainer = explainer,
    metadata = bundle$metadata
  )
  test_bundle_cache$app_data <- app_data
  app_data
}

fixture_csv <- function(name) {
  testthat::test_path("..", "shinytest2", "fixtures", name)
}
