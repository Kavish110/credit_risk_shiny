# Model specifications, tuning, calibration, threshold choice, final
# evaluation and model persistence. Training functions are only called by the
# targets pipeline; the app only uses the loading and scoring functions.

# ---- metrics -----------------------------------------------------------------

#' Metric set used throughout the project
#'
#' ROC AUC (primary), PR AUC and Brier score. The event is the first factor
#' level (`"yes"`), the yardstick default.
#'
#' @return A yardstick metric set.
#' @export
credit_metrics <- function() {
  yardstick::metric_set(yardstick::roc_auc, yardstick::pr_auc, yardstick::brier_class)
}

# ---- resampling and parallelism ---------------------------------------------

#' Stratified cross validation folds
#'
#' @param train Training data.
#' @param v Number of folds.
#' @param seed Random seed.
#'
#' @return An `rset`.
#' @export
make_cv_folds <- function(train,
                          v = project_config("modeling")$cv_folds,
                          seed = project_seed("cv_folds")) {
  set.seed(seed)
  rsample::vfold_cv(train, v = v, strata = "default_next_month")
}

#' Number of parallel workers
#'
#' Cores minus one by default; set `CREDITRISK_WORKERS` to lower it when
#' memory is short (each worker holds a copy of the training data).
#'
#' @return Integer number of workers (at least 1).
#' @export
default_workers <- function() {
  env <- Sys.getenv("CREDITRISK_WORKERS", "")
  if (nzchar(env)) {
    return(max(1L, as.integer(env)))
  }
  max(1L, parallel::detectCores(logical = FALSE) - 1L, na.rm = TRUE)
}

#' Evaluate an expression with a temporary future plan
#'
#' @param expr Expression to evaluate.
#' @param workers Number of workers; 1 runs sequentially.
#'
#' @return The value of `expr`.
#' @export
with_workers <- function(expr, workers = default_workers()) {
  if (workers > 1L && requireNamespace("future", quietly = TRUE)) {
    old_plan <- future::plan(future::multisession, workers = workers)
    on.exit(future::plan(old_plan), add = TRUE)
  }
  force(expr)
}

# ---- model specifications ---------------------------------------------------

#' Model specifications
#'
#' Penalised logistic regression (glmnet, baseline), random forest (ranger)
#' and gradient boosting (xgboost). Engines run single threaded because
#' parallelism happens across resamples.
#'
#' @return A named list of parsnip model specs with tuning placeholders.
#' @export
model_specs <- function() {
  list(
    glmnet = parsnip::logistic_reg(penalty = tune::tune(), mixture = tune::tune()) |>
      parsnip::set_engine("glmnet"),
    ranger = parsnip::rand_forest(mtry = tune::tune(), min_n = tune::tune(), trees = 500) |>
      parsnip::set_engine("ranger", num.threads = 1) |>
      parsnip::set_mode("classification"),
    xgboost = parsnip::boost_tree(
      trees = tune::tune(), tree_depth = tune::tune(), learn_rate = tune::tune(),
      min_n = tune::tune(), loss_reduction = tune::tune(), sample_size = tune::tune(),
      mtry = tune::tune()
    ) |>
      parsnip::set_engine("xgboost", nthread = 1) |>
      parsnip::set_mode("classification")
  )
}

#' Build the three modeling workflows
#'
#' glmnet uses the linear recipe (log transform and normalisation); the tree
#' models use the tree recipe.
#'
#' @param train Training data with a factor target.
#'
#' @return A named list of workflows.
#' @export
credit_workflows <- function(train) {
  specs <- model_specs()
  recipes <- list(
    glmnet = credit_recipe(train, "linear"),
    ranger = credit_recipe(train, "tree"),
    xgboost = credit_recipe(train, "tree")
  )
  stats::setNames(
    lapply(names(specs), function(m) {
      workflows::workflow(preprocessor = recipes[[m]], spec = specs[[m]])
    }),
    names(specs)
  )
}

#' Tuning parameter ranges
#'
#' @param wf A workflow from [credit_workflows()].
#' @param model One of `"glmnet"`, `"ranger"`, `"xgboost"`.
#'
#' @return A dials parameter set with finalised ranges.
#' @export
tuning_params <- function(wf, model) {
  p <- workflows::extract_parameter_set_dials(wf)
  switch(model,
    glmnet = stats::update(p, penalty = dials::penalty(c(-5, -0.5))),
    ranger = stats::update(
      p,
      mtry = dials::mtry(c(2L, 20L)), min_n = dials::min_n(c(5L, 80L))
    ),
    xgboost = stats::update(
      p,
      mtry = dials::mtry(c(3L, 25L)),
      trees = dials::trees(c(200L, 1500L)),
      tree_depth = dials::tree_depth(c(2L, 8L)),
      learn_rate = dials::learn_rate(c(-2.5, -1)),
      min_n = dials::min_n(c(5L, 80L)),
      sample_size = dials::sample_prop(c(0.5, 1))
    ),
    rlang::abort(paste0("Unknown model: ", model))
  )
}

#' Tune one workflow with a space filling grid
#'
#' @param wf Workflow.
#' @param model Model name (used for parameter ranges).
#' @param folds Resamples.
#' @param grid_size Number of candidate configurations.
#' @param seed Random seed.
#' @param workers Parallel workers.
#'
#' @return A `tune_results` object with out of fold predictions saved.
#' @export
tune_credit_model <- function(wf, model, folds, grid_size, seed, workers = default_workers()) {
  params <- tuning_params(wf, model)
  set.seed(seed)
  grid <- dials::grid_space_filling(params, size = grid_size)
  with_workers(
    {
      set.seed(seed)
      tune::tune_grid(
        wf,
        resamples = folds,
        grid = grid,
        metrics = credit_metrics(),
        control = tune::control_grid(save_pred = TRUE, parallel_over = "everything")
      )
    },
    workers = workers
  )
}

#' Compare tuned models
#'
#' For each model, the configuration with the best mean cross validation ROC
#' AUC is reported with its PR AUC and Brier score.
#'
#' @param results Named list of `tune_results`.
#'
#' @return A tibble, one row per model, sorted by ROC AUC.
#' @export
compare_models <- function(results) {
  rows <- lapply(names(results), function(m) {
    res <- results[[m]]
    best <- tune::select_best(res, metric = "roc_auc")
    metrics <- tune::collect_metrics(res)
    metrics <- dplyr::semi_join(metrics, best, by = ".config")
    get <- function(name, col = "mean") metrics[[col]][metrics$.metric == name]
    params <- best[setdiff(names(best), ".config")]
    tibble::tibble(
      model = m,
      n_configs = nrow(tune::show_best(res, metric = "roc_auc", n = Inf)),
      roc_auc = get("roc_auc"),
      roc_auc_se = get("roc_auc", "std_err"),
      pr_auc = get("pr_auc"),
      pr_auc_se = get("pr_auc", "std_err"),
      brier = get("brier_class"),
      brier_se = get("brier_class", "std_err"),
      best_params = paste(
        names(params),
        vapply(params, function(x) format(signif(x, 3)), character(1)),
        sep = " = ", collapse = ", "
      )
    )
  })
  out <- dplyr::bind_rows(rows)
  dplyr::arrange(out, dplyr::desc(.data$roc_auc))
}

#' Finalise the best model's workflow
#'
#' @param workflows Named list of workflows.
#' @param results Named list of `tune_results`.
#' @param model Name of the chosen model.
#'
#' @return A finalised (untrained) workflow.
#' @export
finalize_best_workflow <- function(workflows, results, model) {
  best <- tune::select_best(results[[model]], metric = "roc_auc")
  tune::finalize_workflow(workflows[[model]], best)
}

#' Resample the finalised workflow
#'
#' Produces out of fold predictions for calibration and threshold choice.
#'
#' @param wf Finalised workflow.
#' @param folds Resamples (the same folds used for tuning).
#' @param seed Random seed.
#' @param workers Parallel workers.
#'
#' @return A `resample_results` object with predictions.
#' @export
resample_final <- function(wf, folds, seed, workers = default_workers()) {
  with_workers(
    {
      set.seed(seed)
      tune::fit_resamples(
        wf,
        resamples = folds,
        metrics = credit_metrics(),
        control = tune::control_resamples(save_pred = TRUE)
      )
    },
    workers = workers
  )
}

# ---- calibration --------------------------------------------------------------

#' Compare calibration methods by resampling
#'
#' Uses `probably::cal_validate_*()` on the out of fold predictions to measure
#' metrics before and after logistic and isotonic calibration. (Beta
#' calibration would need the extra betacal package, which is not part of the
#' project stack.)
#'
#' @param resampled `resample_results` from [resample_final()].
#'
#' @return A tibble with one row per method (including `"none"`) and the mean
#'   cross validated Brier score, ROC AUC and PR AUC.
#' @export
evaluate_calibration <- function(resampled) {
  validators <- list(
    logistic = probably::cal_validate_logistic,
    isotonic = probably::cal_validate_isotonic
  )
  rows <- lapply(names(validators), function(m) {
    val <- validators[[m]](resampled, metrics = credit_metrics())
    met <- tune::collect_metrics(val)
    met <- tidyr::pivot_wider(
      met[c(".metric", ".type", "mean")],
      names_from = ".metric", values_from = "mean"
    )
    met$method <- ifelse(met$.type == "calibrated", m, "none")
    met
  })
  out <- dplyr::distinct(dplyr::bind_rows(rows), .data$method, .keep_all = TRUE)
  out <- dplyr::select(out, "method", "brier_class", "roc_auc", "pr_auc")
  dplyr::arrange(out, .data$brier_class)
}

#' Choose a calibration method
#'
#' Calibration is used only if it lowers the cross validated Brier score by at
#' least `min_gain`; otherwise the raw probabilities are kept.
#'
#' @param calibration_table Output of [evaluate_calibration()].
#' @param min_gain Minimum absolute Brier improvement.
#'
#' @return The chosen method name (`"none"`, `"logistic"` or `"isotonic"`).
#' @export
choose_calibration <- function(calibration_table, min_gain = 5e-4) {
  base <- calibration_table$brier_class[calibration_table$method == "none"]
  best <- calibration_table[which.min(calibration_table$brier_class), ]
  if (best$method != "none" && (base - best$brier_class) >= min_gain) best$method else "none"
}

#' Fit a calibrator on out of fold predictions
#'
#' @param oof_preds Out of fold predictions with `default_next_month`,
#'   `.pred_yes` and `.pred_no`.
#' @param method Calibration method, `"none"` returns `NULL`.
#'
#' @return A `cal_object` or `NULL`.
#' @export
fit_calibrator <- function(oof_preds, method) {
  switch(method,
    none = NULL,
    logistic = probably::cal_estimate_logistic(oof_preds, truth = "default_next_month"),
    isotonic = probably::cal_estimate_isotonic(oof_preds, truth = "default_next_month"),
    rlang::abort(paste0("Unknown calibration method: ", method))
  )
}

#' Apply a calibrator to predictions
#'
#' @param preds Predictions with `.pred_yes` and `.pred_no`.
#' @param calibrator A `cal_object` or `NULL` (no calibration).
#'
#' @return `preds` with calibrated probabilities and the raw probability kept
#'   in `.pred_yes_raw`.
#' @export
apply_calibration <- function(preds, calibrator) {
  preds$.pred_yes_raw <- preds$.pred_yes
  if (is.null(calibrator)) {
    return(preds)
  }
  out <- probably::cal_apply(preds, calibrator)
  # keep probabilities strictly inside (0, 1) so log loss style metrics work
  out$.pred_yes <- unname(pmin(pmax(out$.pred_yes, 1e-6), 1 - 1e-6))
  out$.pred_no <- 1 - out$.pred_yes
  out
}

# ---- thresholds and costs ---------------------------------------------------

#' Expected cost at every candidate threshold
#'
#' A client is flagged as a likely defaulter when the predicted probability is
#' at least the threshold. A missed defaulter (false negative) costs
#' `cost_ratio` and a false alarm (false positive) costs 1. Cost is reported
#' per client so it is comparable across data sets.
#'
#' @param truth Factor with levels `c("yes", "no")` or 0/1 integer.
#' @param prob Predicted probability of default.
#' @param cost_ratio Cost of a false negative relative to a false positive.
#' @param thresholds Candidate thresholds.
#'
#' @return A tibble with confusion counts, recall, precision, specificity and
#'   `cost` (expected cost per client) for each threshold.
#' @export
cost_curve <- function(truth, prob, cost_ratio, thresholds = seq(0.01, 0.99, by = 0.01)) {
  y <- if (is.factor(truth)) truth == "yes" else truth == 1
  if (length(y) != length(prob)) {
    rlang::abort("`truth` and `prob` must have the same length.")
  }
  if (!is.numeric(cost_ratio) || length(cost_ratio) != 1L || cost_ratio <= 0) {
    rlang::abort("`cost_ratio` must be a single positive number.")
  }
  n <- length(y)
  rows <- lapply(thresholds, function(t) {
    flag <- prob >= t
    tp <- sum(flag & y)
    fp <- sum(flag & !y)
    fn <- sum(!flag & y)
    tn <- sum(!flag & !y)
    c(
      threshold = t, tp = tp, fp = fp, fn = fn, tn = tn,
      recall = if (tp + fn > 0) tp / (tp + fn) else NA_real_,
      precision = if (tp + fp > 0) tp / (tp + fp) else NA_real_,
      specificity = if (tn + fp > 0) tn / (tn + fp) else NA_real_,
      flagged_rate = (tp + fp) / n,
      cost = (cost_ratio * fn + fp) / n
    )
  })
  tibble::as_tibble(do.call(rbind, rows))
}

#' Threshold that minimises expected cost
#'
#' @inheritParams cost_curve
#'
#' @return A one row tibble from [cost_curve()] for the cheapest threshold.
#' @export
choose_threshold <- function(truth, prob, cost_ratio, thresholds = seq(0.01, 0.99, by = 0.01)) {
  curve <- cost_curve(truth, prob, cost_ratio, thresholds)
  curve[which.min(curve$cost), ]
}

#' Summary metrics at a threshold
#'
#' @param truth Factor target (`"yes"` first) or 0/1.
#' @param prob Predicted probability of default.
#' @param threshold Decision threshold.
#' @param cost_ratio Cost ratio for the expected cost.
#'
#' @return A one row tibble with ROC AUC, PR AUC, Brier score and the
#'   threshold dependent metrics.
#' @export
threshold_metrics <- function(truth, prob, threshold, cost_ratio) {
  truth_f <- if (is.factor(truth)) {
    truth
  } else {
    factor(ifelse(truth == 1, "yes", "no"), c("yes", "no"))
  }
  df <- tibble::tibble(truth = truth_f, .pred_yes = prob, .pred_no = 1 - prob)
  at <- cost_curve(truth_f, prob, cost_ratio, thresholds = threshold)
  tibble::tibble(
    roc_auc = yardstick::roc_auc_vec(df$truth, df$.pred_yes),
    pr_auc = yardstick::pr_auc_vec(df$truth, df$.pred_yes),
    brier = yardstick::brier_class_vec(df$truth, df$.pred_yes),
    threshold = threshold,
    recall = at$recall,
    precision = at$precision,
    specificity = at$specificity,
    accuracy = (at$tp + at$tn) / length(prob),
    flagged_rate = at$flagged_rate,
    expected_cost = at$cost,
    tp = at$tp, fp = at$fp, fn = at$fn, tn = at$tn
  )
}

# ---- final fit and evaluation -----------------------------------------------

#' Fit on the full training split and evaluate once on the test split
#'
#' @param wf Finalised workflow.
#' @param split The `rsplit` from [split_credit_data()], with the target
#'   already a factor.
#' @param seed Random seed.
#'
#' @return The `last_fit` result.
#' @export
fit_final_model <- function(wf, split, seed) {
  set.seed(seed)
  tune::last_fit(wf, split = split, metrics = credit_metrics())
}

#' Error rates by group
#'
#' Used for the fairness check in the model card: default rate, flagged rate,
#' false negative rate (missed defaulters) and false positive rate (false
#' alarms) per group.
#'
#' @param preds Data with `default_next_month` (factor), `.pred_yes` and the
#'   grouping column.
#' @param group Grouping column name.
#' @param threshold Decision threshold.
#'
#' @return A tibble, one row per group.
#' @export
group_error_rates <- function(preds, group, threshold) {
  y <- preds$default_next_month == "yes"
  flag <- preds$.pred_yes >= threshold
  df <- tibble::tibble(group = preds[[group]], y = y, flag = flag, prob = preds$.pred_yes)
  dplyr::summarise(
    dplyr::group_by(df, .data$group),
    n = dplyr::n(),
    default_rate = mean(.data$y),
    mean_predicted = mean(.data$prob),
    flagged_rate = mean(.data$flag),
    false_negative_rate = if (any(.data$y)) mean(!.data$flag[.data$y]) else NA_real_,
    false_positive_rate = if (any(!.data$y)) mean(.data$flag[!.data$y]) else NA_real_,
    .groups = "drop"
  ) |>
    dplyr::mutate(group = as.character(.data$group)) |>
    tibble::add_column(variable = group, .before = 1)
}

#' Age bands used in reporting
#'
#' @param age Integer ages.
#'
#' @return A factor of age bands.
#' @export
age_band <- function(age) {
  cut(age, c(0, 25, 35, 45, 55, Inf), labels = c("<= 25", "26-35", "36-45", "46-55", "56+"))
}

# ---- persistence ------------------------------------------------------------

#' Local pins board for the model
#'
#' @param path Board folder, `models/` by default.
#'
#' @return A pins board.
#' @export
model_board <- function(path = project_path("models")) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  pins::board_folder(path, versioned = TRUE)
}

#' Pin the final model with vetiver
#'
#' The fitted workflow is pinned as a vetiver model with the threshold, cost
#' ratio, calibration method and metrics in its metadata. The calibrator (if
#' any) is pinned next to it, because a `cal_object` is not part of the
#' workflow.
#'
#' @param fitted_wf Fitted workflow.
#' @param calibrator `cal_object` or `NULL`.
#' @param metadata Named list stored as user metadata.
#' @param board Pins board.
#' @param name Model pin name.
#' @param keep Number of versions to keep on the board.
#'
#' @return A list with the model and calibrator pin versions.
#' @export
pin_final_model <- function(fitted_wf, calibrator, metadata,
                            board = model_board(),
                            name = project_config("modeling")$model_name,
                            keep = 3L) {
  v <- vetiver::vetiver_model(
    fitted_wf,
    model_name = name,
    description = "Probability that a credit card client defaults next month",
    metadata = metadata
  )
  vetiver::vetiver_pin_write(board, v)
  cal_name <- paste0(name, "_calibrator")
  pins::pin_write(
    board, list(calibrator = calibrator),
    name = cal_name, type = "rds",
    title = "Probability calibrator for the credit default model"
  )
  for (pin in c(name, cal_name)) {
    suppressMessages(pins::pin_versions_prune(board, pin, n = keep))
  }
  list(
    model = utils::tail(pins::pin_versions(board, name)$version, 1),
    calibrator = utils::tail(pins::pin_versions(board, cal_name)$version, 1)
  )
}

#' Load the pinned model bundle
#'
#' @param board Pins board.
#' @param name Model pin name.
#'
#' @return A list with `model` (vetiver model whose `$model` is the unbundled,
#'   fitted workflow), `calibrator` and `metadata`.
#' @export
load_model_bundle <- function(board = model_board(),
                              name = project_config("modeling")$model_name) {
  if (!pins::pin_exists(board, name)) {
    rlang::abort(c(
      paste0("No pinned model called '", name, "' was found."),
      i = "Run targets::tar_make() to train and pin the model."
    ))
  }
  model <- vetiver::vetiver_pin_read(board, name)
  # vetiver stores workflows bundled (so the xgboost booster survives
  # serialisation); unbundle once here instead of on every prediction.
  model$model <- bundle::unbundle(model$model)
  cal <- pins::pin_read(board, paste0(name, "_calibrator"))
  list(model = model, calibrator = cal$calibrator, metadata = model$metadata$user)
}

#' Score clients with the pinned model
#'
#' @param bundle Output of [load_model_bundle()].
#' @param new_data Data frame with the 23 predictor columns (extra columns are
#'   ignored).
#' @param threshold Decision threshold; defaults to the pinned threshold.
#'
#' @return A tibble with `.pred_yes_raw`, `.pred_yes` (calibrated probability
#'   of default) and `.pred_class` (`"yes"` if flagged).
#' @export
score_clients <- function(bundle, new_data, threshold = bundle$metadata$threshold) {
  x <- new_data[, predictor_columns(), drop = FALSE]
  preds <- stats::predict(bundle$model$model, new_data = x, type = "prob")
  preds <- apply_calibration(preds, bundle$calibrator)
  tibble::tibble(
    .pred_yes_raw = preds$.pred_yes_raw,
    .pred_yes = preds$.pred_yes,
    .pred_class = factor(ifelse(preds$.pred_yes >= threshold, "yes", "no"), c("yes", "no"))
  )
}

# ---- pipeline helpers -------------------------------------------------------

#' Convert the target inside a split to a factor
#'
#' @param split `rsplit` with a 0/1 integer target.
#'
#' @return The same split with the target converted by [prepare_model_data()].
#' @export
prepare_model_split <- function(split) {
  split$data <- prepare_model_data(split$data)
  split
}

#' Attach client details to predictions
#'
#' Joins predictions (which carry `.row`, the row number in `data`) to the id
#' and the attributes used for reporting and fairness checks. Note that
#' `.row` refers to the data the resamples were made from: the training data
#' for `fit_resamples()`, but the full data (`split$data`) for `last_fit()`.
#' As a safeguard the function checks that the target in `data` matches the
#' truth column of `preds` row by row.
#'
#' @param preds Predictions with `.row`, `.pred_yes`, `.pred_yes_raw` and the
#'   target.
#' @param data The data the rows refer to.
#'
#' @return A tibble with one row per client.
#' @export
prediction_frame <- function(preds, data) {
  preds <- preds[order(preds$.row), , drop = FALSE]
  if (any(preds$.row > nrow(data))) {
    rlang::abort(
      "Prediction rows point outside `data`; pass the data the resamples were made from."
    )
  }
  rows <- data[preds$.row, , drop = FALSE]
  y_data <- rows$default_next_month
  y_data <- if (is.factor(y_data)) as.character(y_data) else ifelse(y_data == 1, "yes", "no")
  if (!identical(y_data, as.character(preds$default_next_month))) {
    rlang::abort("Predictions and `data` disagree on the target; rows are misaligned.")
  }
  tibble::tibble(
    id = rows$id,
    default_next_month = preds$default_next_month,
    .pred_yes = preds$.pred_yes,
    .pred_yes_raw = preds$.pred_yes_raw,
    sex = rows$sex,
    education = rows$education,
    marriage = rows$marriage,
    age = rows$age,
    age_band = age_band(rows$age),
    limit_bal = rows$limit_bal
  )
}

#' Stop if results look too good to be true
#'
#' On this dataset a ROC AUC above roughly 0.80 is already strong; above 0.95
#' almost certainly means target leakage.
#'
#' @param roc_auc ROC AUC value(s).
#' @param max_auc Largest plausible value.
#'
#' @return `TRUE` invisibly when the check passes.
#' @export
check_leakage <- function(roc_auc, max_auc = 0.95) {
  if (any(roc_auc > max_auc)) {
    rlang::abort(c(
      sprintf("ROC AUC of %.3f is suspiciously high.", max(roc_auc)),
      i = "Check for target leakage before continuing."
    ))
  }
  invisible(TRUE)
}

#' Model metadata for the vetiver pin
#'
#' Plain lists and scalars only, so the metadata serialises to YAML.
#'
#' @param model_name Winning model.
#' @param threshold Chosen threshold (one row of [cost_curve()] output).
#' @param cost_ratio Cost ratio used.
#' @param calibration_method Calibration method.
#' @param cv_metrics,test_metrics One row tibbles from [threshold_metrics()].
#' @param comparison Model comparison table.
#' @param n_train,n_test Row counts.
#'
#' @return A named list.
#' @export
build_model_metadata <- function(model_name, threshold, cost_ratio, calibration_method,
                                 cv_metrics, test_metrics, comparison, n_train, n_test) {
  as_plain <- function(x) lapply(as.list(x), function(v) if (is.numeric(v)) signif(v, 7) else v)
  list(
    best_model = model_name,
    threshold = threshold$threshold,
    cost_ratio = cost_ratio,
    calibration = calibration_method,
    cv_metrics = as_plain(cv_metrics),
    test_metrics = as_plain(test_metrics),
    model_comparison = lapply(seq_len(nrow(comparison)), function(i) as_plain(comparison[i, ])),
    n_train = n_train,
    n_test = n_test,
    predictors = predictor_columns(),
    trained_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
  )
}

#' Write a data frame to CSV, creating the folder if needed
#'
#' @param df Data frame.
#' @param path Output path.
#'
#' @return `path`.
#' @export
write_csv_file <- function(df, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(df, path, row.names = FALSE)
  path
}
