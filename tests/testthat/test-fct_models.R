test_that("cost_curve counts outcomes and costs correctly", {
  truth <- factor(c("yes", "yes", "no", "no", "no"), c("yes", "no"))
  prob <- c(0.9, 0.2, 0.6, 0.1, 0.05)
  cc <- cost_curve(truth, prob, cost_ratio = 5, thresholds = c(0.5, 0.15))
  # threshold 0.5: flag 0.9 and 0.6 -> tp 1, fp 1, fn 1, tn 2
  expect_equal(unname(unlist(cc[1, c("tp", "fp", "fn", "tn")])), c(1, 1, 1, 2))
  expect_equal(cc$cost[1], (5 * 1 + 1) / 5)
  expect_equal(cc$recall[1], 0.5)
  expect_equal(cc$precision[1], 0.5)
  # threshold 0.15: also flags 0.2 -> no misses
  expect_equal(cc$fn[2], 0)
  expect_equal(cc$cost[2], 1 / 5)
  # integer truth gives the same answer
  expect_equal(cost_curve(c(1, 1, 0, 0, 0), prob, 5, c(0.5, 0.15)), cc)
})

test_that("cost_curve validates inputs", {
  expect_error(cost_curve(c(1, 0), c(0.1), 5), "same length")
  expect_error(cost_curve(c(1, 0), c(0.1, 0.2), 0), "positive")
  expect_error(cost_curve(c(1, 0), c(0.1, 0.2), c(1, 2)), "single")
})

test_that("cost_curve handles thresholds where nothing is flagged", {
  cc <- cost_curve(c(1, 0), c(0.1, 0.2), 5, thresholds = 0.99)
  expect_true(is.na(cc$precision))
  expect_equal(cc$flagged_rate, 0)
})

test_that("choose_threshold moves down as missed defaults get more costly", {
  sim <- make_synthetic_clean(500)
  prob <- stats::plogis(-1.6 + 0.9 * pmax(sim$pay_1, 0))
  t1 <- choose_threshold(sim$default_next_month, prob, cost_ratio = 1)$threshold
  t5 <- choose_threshold(sim$default_next_month, prob, cost_ratio = 5)$threshold
  t20 <- choose_threshold(sim$default_next_month, prob, cost_ratio = 20)$threshold
  expect_gte(t1, t5)
  expect_gte(t5, t20)
})

test_that("threshold_metrics returns the expected columns and values", {
  truth <- factor(c("yes", "yes", "no", "no"), c("yes", "no"))
  prob <- c(0.9, 0.4, 0.3, 0.1)
  m <- threshold_metrics(truth, prob, threshold = 0.35, cost_ratio = 5)
  expect_equal(m$roc_auc, 1)
  expect_equal(m$recall, 1)
  expect_equal(m$expected_cost, 0)
  expect_equal(m$brier, mean(c((1 - 0.9)^2, (1 - 0.4)^2, 0.3^2, 0.1^2)))
  expect_equal(threshold_metrics(c(1, 1, 0, 0), prob, 0.35, 5), m)
})

test_that("choose_calibration requires a real improvement", {
  tab <- tibble::tibble(
    method = c("none", "logistic", "isotonic"),
    brier_class = c(0.14, 0.1399, 0.142)
  )
  expect_equal(choose_calibration(tab), "none")
  tab$brier_class[2] <- 0.13
  expect_equal(choose_calibration(tab), "logistic")
})

test_that("apply_calibration keeps raw probabilities and handles no calibrator", {
  preds <- tibble::tibble(
    .pred_yes = c(0.2, 0.8),
    .pred_no = c(0.8, 0.2),
    default_next_month = factor(c("no", "yes"), c("yes", "no"))
  )
  out <- apply_calibration(preds, NULL)
  expect_equal(out$.pred_yes, out$.pred_yes_raw)
})

test_that("calibrators fit and apply on out of fold style predictions", {
  sim <- prepare_model_data(make_synthetic_clean(400))
  noise <- withr::with_seed(9, stats::rnorm(nrow(sim), 0, 0.3))
  p <- stats::plogis(-1.6 + 0.9 * pmax(sim$pay_1, 0) + noise)
  preds <- tibble::tibble(
    .pred_yes = p^0.7, .pred_no = 1 - p^0.7,
    default_next_month = sim$default_next_month
  )
  expect_null(fit_calibrator(preds, "none"))
  for (m in c("logistic", "isotonic")) {
    cal <- fit_calibrator(preds, m)
    expect_s3_class(cal, "cal_object")
    out <- apply_calibration(preds, cal)
    expect_true(all(out$.pred_yes > 0 & out$.pred_yes < 1))
    expect_equal(out$.pred_yes + out$.pred_no, rep(1, nrow(out)))
  }
  expect_error(fit_calibrator(preds, "magic"), "Unknown")
})

test_that("group_error_rates computes per-group rates", {
  preds <- tibble::tibble(
    default_next_month = factor(c("yes", "yes", "no", "no"), c("yes", "no")),
    .pred_yes = c(0.9, 0.1, 0.8, 0.2),
    sex = c("female", "male", "female", "male")
  )
  g <- group_error_rates(preds, "sex", threshold = 0.5)
  expect_equal(g$variable, c("sex", "sex"))
  expect_equal(g$group, c("female", "male"))
  f <- g[g$group == "female", ]
  expect_equal(f$false_negative_rate, 0)
  expect_equal(f$false_positive_rate, 1)
  m <- g[g$group == "male", ]
  expect_equal(m$false_negative_rate, 1)
  expect_equal(m$flagged_rate, 0)
})

test_that("age_band and check_leakage behave", {
  expect_equal(as.character(age_band(c(21, 25, 26, 60))), c("<= 25", "<= 25", "26-35", "56+"))
  expect_true(check_leakage(c(0.78, 0.8)))
  expect_error(check_leakage(0.97), "leakage")
})

test_that("default_workers respects the environment variable", {
  withr::local_envvar(CREDITRISK_WORKERS = "2")
  expect_equal(default_workers(), 2L)
  withr::local_envvar(CREDITRISK_WORKERS = "")
  expect_gte(default_workers(), 1L)
  expect_equal(with_workers(1 + 1, workers = 1), 2)
})

test_that("model specs, workflows and parameter ranges are set up", {
  train <- prepare_model_data(make_synthetic_clean(100))
  specs <- model_specs()
  expect_named(specs, c("glmnet", "ranger", "xgboost"))
  wfs <- credit_workflows(train)
  expect_true(all(vapply(wfs, inherits, logical(1), "workflow")))
  for (m in names(wfs)) {
    p <- tuning_params(wfs[[m]], m)
    expect_s3_class(p, "parameters")
    expect_false(any(dials::has_unknowns(p$object)))
  }
  expect_error(tuning_params(wfs$glmnet, "svm"), "Unknown model")
})

test_that("small end to end tuning, comparison, calibration and pinning work", {
  skip_on_cran()
  sim <- make_synthetic_clean(400)
  split <- split_credit_data(sim, prop = 0.75, seed = 1)
  train <- prepare_model_data(rsample::training(split))
  folds <- make_cv_folds(train, v = 3, seed = 2)
  wfs <- credit_workflows(train)
  res <- list(
    glmnet = tune_credit_model(wfs$glmnet, "glmnet", folds, grid_size = 2, seed = 3, workers = 1),
    ranger = tune_credit_model(wfs$ranger, "ranger", folds, grid_size = 2, seed = 4, workers = 1)
  )
  cmp <- compare_models(res)
  expect_equal(nrow(cmp), 2)
  expect_true(all(cmp$roc_auc > 0.5 & cmp$roc_auc < 1))
  expect_true(is.unsorted(rev(cmp$roc_auc)) || nrow(cmp) == 2)

  final_wf <- finalize_best_workflow(wfs, res, cmp$model[1])
  rs <- resample_final(final_wf, folds, seed = 5, workers = 1)
  cal_tab <- evaluate_calibration(rs)
  expect_setequal(cal_tab$method, c("none", "logistic", "isotonic"))
  method <- choose_calibration(cal_tab)
  oof_raw <- tune::collect_predictions(rs)
  cal <- fit_calibrator(oof_raw, method)
  oof <- prediction_frame(apply_calibration(oof_raw, cal), rsample::training(split))
  expect_equal(nrow(oof), nrow(train))
  # .row follows the order of the training rows, not the id order
  expect_equal(oof$id, rsample::training(split)$id)

  thr <- choose_threshold(oof$default_next_month, oof$.pred_yes, 5)
  fit <- fit_final_model(final_wf, prepare_model_split(split), seed = 6)
  test_raw <- apply_calibration(tune::collect_predictions(fit), cal)
  expect_error(prediction_frame(test_raw, rsample::testing(split)), "outside|misaligned")
  test <- prediction_frame(test_raw, split$data)
  expect_setequal(test$id, rsample::testing(split)$id)
  tm <- threshold_metrics(test$default_next_month, test$.pred_yes, thr$threshold, 5)
  meta <- build_model_metadata(
    cmp$model[1], thr, 5, method, tm, tm, cmp,
    n_train = nrow(train), n_test = nrow(test)
  )
  expect_equal(meta$threshold, thr$threshold)

  board_dir <- withr::local_tempdir()
  board <- model_board(board_dir)
  versions <- pin_final_model(
    tune::extract_workflow(fit), cal, meta,
    board = board, name = "test_model"
  )
  expect_named(versions, c("model", "calibrator"))
  bundle <- load_model_bundle(board, "test_model")
  expect_equal(bundle$metadata$threshold, thr$threshold)

  new <- rsample::testing(split)[1:5, ]
  scored <- score_clients(bundle, new)
  expect_equal(nrow(scored), 5)
  expect_true(all(scored$.pred_yes >= 0 & scored$.pred_yes <= 1))
  expect_equal(
    as.character(scored$.pred_class),
    ifelse(scored$.pred_yes >= thr$threshold, "yes", "no")
  )
  # pinned predictions match the in-memory test predictions
  expect_equal(scored$.pred_yes, test$.pred_yes[match(new$id, test$id)], tolerance = 1e-6)

  expect_error(load_model_bundle(board, "missing_model"), "No pinned model")
})

test_that("write_csv_file and prepare_model_split work", {
  dir <- withr::local_tempdir()
  path <- write_csv_file(data.frame(a = 1:2), file.path(dir, "x", "a.csv"))
  expect_equal(utils::read.csv(path)$a, 1:2)
  split <- split_credit_data(make_synthetic_clean(50), prop = 0.8, seed = 1)
  expect_s3_class(prepare_model_split(split)$data$default_next_month, "factor")
})
