# Model explanations with DALEX / DALEXtra.
#
# All explanations are at the level of the 23 original client attributes (the
# workflow applies the recipe internally), so permuting `pay_1` also changes
# the features derived from it. Predictions are the calibrated probabilities
# the app shows, not the raw model scores.

# Readable labels for the original predictors.
feature_labels <- function() {
  months <- c("Sep", "Aug", "Jul", "Jun", "May", "Apr")
  c(
    limit_bal = "Credit limit",
    sex = "Sex",
    education = "Education",
    marriage = "Marital status",
    age = "Age",
    stats::setNames(paste0("Repayment status (", months, ")"), paste0("pay_", 1:6)),
    stats::setNames(paste0("Bill amount (", months, ")"), paste0("bill_amt", 1:6)),
    stats::setNames(paste0("Payment amount (", months, ")"), paste0("pay_amt", 1:6))
  )
}

#' Readable label for a predictor
#'
#' @param x Predictor column names.
#'
#' @return Character vector of labels (unknown names are returned unchanged).
#' @export
feature_label <- function(x) {
  lab <- unname(feature_labels()[x])
  ifelse(is.na(lab), x, lab)
}

#' Prediction function that applies the calibrator
#'
#' @param calibrator A `cal_object` or `NULL`.
#'
#' @return A function `(model, newdata)` returning calibrated probabilities of
#'   default.
#' @export
calibrated_predict_function <- function(calibrator) {
  force(calibrator)
  function(model, newdata) {
    p <- stats::predict(model, new_data = newdata, type = "prob")
    apply_calibration(p, calibrator)$.pred_yes
  }
}

#' Build a DALEX explainer for the pinned model
#'
#' @param bundle Output of [load_model_bundle()].
#' @param data Data with the predictors and the target (training data).
#' @param n Number of rows to sample as the explainer's reference data.
#' @param seed Random seed for the sample.
#'
#' @return A DALEX `explainer`.
#' @export
build_explainer <- function(bundle, data, n = 1000, seed = project_seed("explain")) {
  if (nrow(data) > n) {
    set.seed(seed)
    data <- data[sample.int(nrow(data), n), , drop = FALSE]
  }
  y <- data$default_next_month
  y <- if (is.factor(y)) as.integer(y == "yes") else as.integer(y)
  DALEXtra::explain_tidymodels(
    model = bundle$model$model,
    data = as.data.frame(data[, predictor_columns(), drop = FALSE]),
    y = y,
    predict_function = calibrated_predict_function(bundle$calibrator),
    label = bundle$metadata$best_model %||% "model",
    type = "classification",
    verbose = FALSE,
    precalculate = FALSE
  )
}

#' Permutation variable importance
#'
#' Importance is the drop in ROC AUC (1 - AUC loss) when a variable is
#' shuffled, averaged over `B` permutations.
#'
#' @param explainer A DALEX explainer.
#' @param B Number of permutations.
#' @param N Number of rows sampled per permutation.
#' @param seed Random seed.
#'
#' @return A tibble with `variable`, `label`, `mean_loss`, `min_loss`,
#'   `max_loss` (loss increase versus the full model), sorted by importance.
#' @export
compute_variable_importance <- function(explainer, B = 10, N = 3000,
                                        seed = project_seed("explain")) {
  set.seed(seed)
  mp <- DALEX::model_parts(
    explainer,
    loss_function = DALEX::loss_one_minus_auc,
    B = B, N = N, type = "difference"
  )
  mp <- tibble::as_tibble(as.data.frame(mp))
  mp <- mp[!mp$variable %in% c("_full_model_", "_baseline_"), , drop = FALSE]
  perms <- mp[mp$permutation != 0, , drop = FALSE]
  out <- dplyr::summarise(
    dplyr::group_by(perms, .data$variable),
    mean_loss = mean(.data$dropout_loss),
    min_loss = min(.data$dropout_loss),
    max_loss = max(.data$dropout_loss),
    .groups = "drop"
  )
  out$label <- feature_label(out$variable)
  out <- dplyr::arrange(out, dplyr::desc(.data$mean_loss))
  dplyr::relocate(out, "label", .after = "variable")
}

#' Most important variables
#'
#' @param importance Output of [compute_variable_importance()].
#' @param n Number of variables.
#'
#' @return Character vector of variable names.
#' @export
top_features <- function(importance, n = 5) {
  utils::head(importance$variable[order(-importance$mean_loss)], n)
}

#' Plot permutation importance
#'
#' @param importance Output of [compute_variable_importance()].
#' @param top_n Number of variables to show.
#'
#' @return A ggplot object.
#' @export
plot_variable_importance <- function(importance, top_n = 15) {
  pal <- credit_palette()
  imp <- utils::head(importance[order(-importance$mean_loss), ], top_n)
  imp$label <- factor(imp$label, levels = rev(imp$label))
  ggplot2::ggplot(imp, ggplot2::aes(y = .data$label, x = .data$mean_loss)) +
    ggplot2::geom_col(fill = pal$accent, width = 0.6) +
    ggplot2::geom_errorbar(
      ggplot2::aes(xmin = .data$min_loss, xmax = .data$max_loss),
      width = 0.25, colour = pal$neutral, orientation = "y"
    ) +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::labs(
      x = "Drop in ROC AUC when the variable is shuffled",
      y = NULL,
      caption = "Bars: mean over permutations; whiskers: min to max."
    ) +
    theme_credit() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

#' Partial dependence profiles
#'
#' Computes profiles separately for numeric and categorical variables.
#'
#' @param explainer A DALEX explainer.
#' @param variables Variables to profile.
#' @param N Number of observations used.
#' @param grid_points Grid size for numeric variables.
#' @param seed Random seed.
#'
#' @return A tibble with `variable`, `label`, `x` (character), `x_num`
#'   (numeric or `NA`) and `yhat` (mean predicted probability of default).
#' @export
compute_partial_dependence <- function(explainer, variables, N = 500, grid_points = 40,
                                       seed = project_seed("explain")) {
  cats <- intersect(variables, names(category_levels()))
  nums <- setdiff(variables, cats)
  run <- function(vars, type) {
    if (length(vars) == 0) {
      return(NULL)
    }
    set.seed(seed)
    mp <- DALEX::model_profile(
      explainer,
      variables = vars, N = N, type = "partial",
      variable_type = type, grid_points = grid_points
    )
    prof <- as.data.frame(mp$agr_profiles)
    tibble::tibble(
      variable = as.character(prof[["_vname_"]]),
      x = as.character(prof[["_x_"]]),
      x_num = if (type == "numerical") as.numeric(as.character(prof[["_x_"]])) else NA_real_,
      yhat = prof[["_yhat_"]]
    )
  }
  out <- dplyr::bind_rows(run(nums, "numerical"), run(cats, "categorical"))
  out$label <- feature_label(out$variable)
  dplyr::relocate(out, "label", .after = "variable")
}

#' Plot a partial dependence profile
#'
#' @param pdp Output of [compute_partial_dependence()].
#' @param variable Variable to plot.
#'
#' @return A ggplot object.
#' @export
plot_partial_dependence <- function(pdp, variable) {
  pal <- credit_palette()
  d <- pdp[pdp$variable == variable, , drop = FALSE]
  if (nrow(d) == 0) {
    rlang::abort(paste0("No partial dependence profile for '", variable, "'."))
  }
  label <- d$label[1]
  accuracy <- if (diff(range(d$yhat)) > 0.05) 1 else 0.1
  y_scale <- ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = accuracy))
  is_status <- grepl("^pay_[1-6]$", variable)
  if (all(is.na(d$x_num))) {
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$x, y = .data$yhat)) +
      ggplot2::geom_col(fill = pal$accent, width = 0.5) +
      ggplot2::geom_text(ggplot2::aes(label = fmt_pct(.data$yhat)), vjust = -0.4, size = 3.2)
  } else {
    p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$x_num, y = .data$yhat)) +
      ggplot2::geom_line(colour = pal$accent, linewidth = 0.9) +
      ggplot2::geom_point(colour = pal$accent, size = 1.2) +
      if (is_status) {
        ggplot2::scale_x_continuous(breaks = -2:8)
      } else {
        ggplot2::scale_x_continuous(labels = scales::label_comma())
      }
  }
  p +
    y_scale +
    ggplot2::labs(
      x = label,
      y = "Average predicted default probability",
      title = paste("Partial dependence:", label)
    ) +
    theme_credit()
}

#' Local explanation for one client
#'
#' @param explainer A DALEX explainer.
#' @param client One row data frame with the 23 predictors.
#' @param type `"break_down"` (fast, default) or `"shap"` (averaged over
#'   orderings, slower).
#' @param B Number of orderings for SHAP.
#' @param seed Random seed.
#'
#' @return A tibble with `variable`, `label`, `value`, `contribution` and
#'   rows for the intercept and the prediction.
#' @export
explain_client <- function(explainer, client, type = c("break_down", "shap"), B = 10,
                           seed = project_seed("explain")) {
  type <- match.arg(type)
  client <- as.data.frame(client[, predictor_columns(), drop = FALSE])
  if (nrow(client) != 1) {
    rlang::abort("Exactly one client is needed for a local explanation.")
  }
  set.seed(seed)
  pp <- DALEX::predict_parts(explainer, new_observation = client, type = type, B = B)
  pp <- as.data.frame(pp)
  if (type == "shap") {
    pp <- pp[pp$B == 0 | is.null(pp$B), , drop = FALSE]
    pp <- dplyr::summarise(
      dplyr::group_by(pp, .data$variable_name, .data$variable_value),
      contribution = mean(.data$contribution), .groups = "drop"
    )
    base <- mean(explainer$predict_function(explainer$model, explainer$data))
    pred <- explainer$predict_function(explainer$model, client)
    pp <- dplyr::bind_rows(
      tibble::tibble(variable_name = "intercept", variable_value = "", contribution = base),
      pp,
      tibble::tibble(variable_name = "prediction", variable_value = "", contribution = pred)
    )
  }
  out <- tibble::tibble(
    variable = as.character(pp$variable_name),
    value = as.character(pp$variable_value),
    contribution = pp$contribution
  )
  # DALEX names the first row "intercept" and leaves the final (prediction)
  # row's variable name empty
  out$variable[out$variable == ""] <- "prediction"
  out$label <- ifelse(
    out$variable %in% c("intercept", "prediction"),
    tools::toTitleCase(out$variable),
    paste0(feature_label(out$variable), " = ", out$value)
  )
  dplyr::relocate(out, "label", .after = "variable")
}

#' Plot a local explanation
#'
#' Horizontal bars of each variable's contribution to the predicted
#' probability, largest first; orange raises the risk, blue lowers it. Small
#' contributions are grouped as "Other variables".
#'
#' @param explanation Output of [explain_client()].
#' @param top_n Number of variables shown individually.
#'
#' @return A ggplot object.
#' @export
plot_client_explanation <- function(explanation, top_n = 10) {
  pal <- credit_palette()
  base <- explanation$contribution[explanation$variable == "intercept"]
  pred <- explanation$contribution[explanation$variable == "prediction"]
  parts <- explanation[!explanation$variable %in% c("intercept", "prediction"), , drop = FALSE]
  parts <- parts[order(-abs(parts$contribution)), , drop = FALSE]
  if (nrow(parts) > top_n) {
    rest <- parts[-seq_len(top_n), , drop = FALSE]
    parts <- dplyr::bind_rows(
      parts[seq_len(top_n), , drop = FALSE],
      tibble::tibble(
        variable = "other", label = "Other variables",
        value = "", contribution = sum(rest$contribution)
      )
    )
  }
  parts$direction <- ifelse(parts$contribution >= 0, "Raises risk", "Lowers risk")
  parts$label <- factor(parts$label, levels = rev(parts$label))
  signed_pts <- function(x) paste0(ifelse(x > 0, "+", ""), round(100 * x, 1), " pts")
  ggplot2::ggplot(
    parts,
    ggplot2::aes(x = .data$contribution, y = .data$label, fill = .data$direction)
  ) +
    ggplot2::geom_col(width = 0.6) +
    ggplot2::geom_vline(xintercept = 0, colour = pal$neutral) +
    ggplot2::scale_fill_manual(
      values = c("Raises risk" = pal$yes, "Lowers risk" = pal$no),
      breaks = c("Raises risk", "Lowers risk"),
      name = NULL
    ) +
    ggplot2::scale_x_continuous(labels = signed_pts) +
    ggplot2::labs(
      x = "Change in predicted default probability (percentage points)",
      y = NULL,
      caption = sprintf(
        "Average client: %s. This client: %s.",
        fmt_pct(base), fmt_pct(pred)
      )
    ) +
    theme_credit() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
