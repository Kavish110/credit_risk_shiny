# Full data and modeling pipeline. Run targets::tar_make() from the project
# root (_targets.yaml points targets at this script and at the _targets/ store).
# The Shiny app never trains models: it only reads what this pipeline writes
# to data/ and models/.

library(targets)
library(tarchetypes)

# Load the project functions (R/fct_*.R etc.) into the pipeline environment so
# targets can track changes to them.
tar_source("R")

tar_option_set(
  packages = c("recipes", "parsnip", "workflows", "tune", "yardstick", "probably"),
  seed = project_seed("split")
)

list(
  # ---- Phase 2: ingestion and validation -----------------------------------
  tar_target(raw_file, download_raw_data(), format = "file"),
  tar_target(
    raw_checksum,
    check_raw_checksum(raw_file, file.path(project_root(), "pipeline", "raw_data.md5"))
  ),
  tar_target(raw_data, {
    raw_checksum
    read_raw_data(raw_file)
  }),
  tar_target(clean_data_unchecked, clean_credit_data(raw_data)),
  # stops the pipeline with a list of failed rules if anything is wrong
  tar_target(validation_agent, validate_credit_data(clean_data_unchecked)),
  tar_target(
    validation_report,
    export_validation_report(validation_agent, project_path("reports", "data_validation.html")),
    format = "file"
  ),
  tar_target(clean_data, {
    validation_agent
    clean_data_unchecked
  }),
  tar_target(
    clean_file,
    write_parquet_file(clean_data, project_path("data", "credit_clean.parquet")),
    format = "file"
  ),
  tar_target(data_split, split_credit_data(clean_data)),
  tar_target(
    train_file,
    write_parquet_file(rsample::training(data_split), project_path("data", "train.parquet")),
    format = "file"
  ),
  # The test split is written once here and only read again by final_eval.
  tar_target(
    test_file,
    write_parquet_file(rsample::testing(data_split), project_path("data", "test.parquet")),
    format = "file"
  ),
  tar_target(train_data, prepare_model_data(rsample::training(data_split))),

  # ---- Phase 5: modeling and evaluation --------------------------------------
  # Everything up to final_fit uses the training split only.
  tar_target(modeling_config, project_config("modeling")),
  tar_target(cv_folds, make_cv_folds(train_data)),
  tar_target(model_workflows, credit_workflows(train_data)),
  tar_target(
    tune_glmnet,
    tune_credit_model(
      model_workflows$glmnet, "glmnet", cv_folds,
      grid_size = modeling_config$grid_size_glmnet, seed = project_seed("tune_glmnet")
    )
  ),
  tar_target(
    tune_ranger,
    tune_credit_model(
      model_workflows$ranger, "ranger", cv_folds,
      grid_size = modeling_config$grid_size_rf, seed = project_seed("tune_rf")
    )
  ),
  tar_target(
    tune_xgboost,
    tune_credit_model(
      model_workflows$xgboost, "xgboost", cv_folds,
      grid_size = modeling_config$grid_size_xgb, seed = project_seed("tune_xgb")
    )
  ),
  tar_target(
    tuning_results,
    list(glmnet = tune_glmnet, ranger = tune_ranger, xgboost = tune_xgboost)
  ),
  tar_target(model_comparison, compare_models(tuning_results)),
  tar_target(cv_leakage_check, check_leakage(model_comparison$roc_auc)),
  tar_target(
    model_comparison_file,
    write_csv_file(model_comparison, project_path("reports", "model_comparison.csv")),
    format = "file"
  ),
  tar_target(best_model_name, {
    cv_leakage_check
    model_comparison$model[1]
  }),
  tar_target(
    final_workflow,
    finalize_best_workflow(model_workflows, tuning_results, best_model_name)
  ),
  # Out of fold predictions of the chosen configuration: used for calibration
  # and threshold choice, never the test split.
  tar_target(
    final_resamples,
    resample_final(final_workflow, cv_folds, seed = project_seed("calibration"))
  ),
  tar_target(calibration_table, evaluate_calibration(final_resamples)),
  tar_target(
    calibration_file,
    write_csv_file(calibration_table, project_path("reports", "calibration_comparison.csv")),
    format = "file"
  ),
  tar_target(calibration_method, choose_calibration(calibration_table)),
  tar_target(oof_raw, tune::collect_predictions(final_resamples)),
  tar_target(calibrator, fit_calibrator(oof_raw, calibration_method)),
  tar_target(
    oof_preds,
    prediction_frame(apply_calibration(oof_raw, calibrator), rsample::training(data_split))
  ),
  tar_target(cost_ratio, modeling_config$cost_ratio_fn_fp),
  tar_target(
    threshold_choice,
    choose_threshold(oof_preds$default_next_month, oof_preds$.pred_yes, cost_ratio)
  ),
  tar_target(
    cv_metrics,
    threshold_metrics(
      oof_preds$default_next_month, oof_preds$.pred_yes,
      threshold_choice$threshold, cost_ratio
    )
  ),
  # The only place the test split is used: one final fit and evaluation.
  tar_target(
    final_fit,
    fit_final_model(final_workflow, prepare_model_split(data_split), project_seed("final_fit"))
  ),
  tar_target(
    test_preds,
    prediction_frame(
      apply_calibration(tune::collect_predictions(final_fit), calibrator),
      data_split$data # last_fit's .row indexes the full data, not the test subset
    )
  ),
  tar_target(
    test_metrics,
    threshold_metrics(
      test_preds$default_next_month, test_preds$.pred_yes,
      threshold_choice$threshold, cost_ratio
    )
  ),
  tar_target(test_leakage_check, check_leakage(test_metrics$roc_auc)),
  tar_target(
    metrics_file,
    write_csv_file(
      dplyr::bind_rows(
        dplyr::mutate(cv_metrics, data = "cross validation (out of fold)", .before = 1),
        dplyr::mutate(test_metrics, data = "test", .before = 1)
      ),
      project_path("reports", "final_metrics.csv")
    ),
    format = "file"
  ),
  tar_target(
    fairness_table,
    dplyr::bind_rows(lapply(
      c("sex", "age_band", "education"),
      function(g) group_error_rates(test_preds, g, threshold_choice$threshold)
    ))
  ),
  tar_target(
    fairness_file,
    write_csv_file(fairness_table, project_path("reports", "fairness_test.csv")),
    format = "file"
  ),
  tar_target(
    oof_preds_file,
    write_parquet_file(oof_preds, project_path("data", "oof_predictions.parquet")),
    format = "file"
  ),
  tar_target(
    test_preds_file,
    write_parquet_file(test_preds, project_path("data", "test_predictions.parquet")),
    format = "file"
  ),
  tar_target(fitted_workflow, tune::extract_workflow(final_fit)),
  tar_target(
    model_metadata,
    build_model_metadata(
      model_name = best_model_name, threshold = threshold_choice, cost_ratio = cost_ratio,
      calibration_method = calibration_method, cv_metrics = cv_metrics,
      test_metrics = test_metrics, comparison = model_comparison,
      n_train = nrow(train_data), n_test = nrow(test_preds)
    )
  ),
  tar_target(pinned_model, {
    test_leakage_check
    pin_final_model(fitted_workflow, calibrator, model_metadata)
  }),

  # ---- Phase 6: explainability ------------------------------------------------
  # Explanations use the pinned model, so they describe exactly what the app
  # serves. Computed here because they are too slow to compute per session.
  tar_target(explain_config, project_config("explain")),
  tar_target(explain_bundle, {
    pinned_model
    load_model_bundle()
  }),
  tar_target(
    explainer,
    build_explainer(
      explain_bundle, rsample::training(data_split),
      n = explain_config$n_sample_importance
    )
  ),
  tar_target(
    variable_importance,
    compute_variable_importance(explainer, B = explain_config$n_permutations, N = NULL)
  ),
  tar_target(top_five_features, top_features(variable_importance, explain_config$n_top_features)),
  tar_target(
    partial_dependence,
    compute_partial_dependence(explainer, predictor_columns(), N = explain_config$n_sample_profile)
  ),
  tar_target(
    importance_file,
    write_parquet_file(variable_importance, project_path("data", "explain_importance.parquet")),
    format = "file"
  ),
  tar_target(
    pdp_file,
    write_parquet_file(partial_dependence, project_path("data", "explain_pdp.parquet")),
    format = "file"
  ),

  # ---- Phase 3 report, rebuilt when the training data changes -----------------
  tar_quarto(eda_report, path = "reports/eda.qmd", quiet = TRUE)
)
