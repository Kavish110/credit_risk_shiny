# Feature engineering with recipes.
#
# Design note: engineered features are built as base R expressions (no calls
# to project helper functions) and stored as quosures bound to the base
# environment. The prepped recipe is serialised inside the pinned vetiver
# model and baked in a different R session (the app, the Docker image), so it
# must not depend on functions that only exist where the pipeline ran.

# Cap for payment ratios: a client paying 50 times last month's bill is no
# more informative than one paying 10 times, and the cap stops a few extreme
# values from dominating the linear model.
payment_ratio_cap <- function() 10

# Wrap an expression so that NaN, Inf and NA become 0. Used as the explicit
# last line of defence after each ratio has already guarded its denominator.
finite_or_zero <- function(expr) {
  rlang::expr(ifelse(is.finite(!!expr), !!expr, 0))
}

# x / den, falling back to `fallback` when den <= 0 (zero or credit balance).
guarded_ratio <- function(num, den, fallback, cap = NULL) {
  ratio <- rlang::expr(!!num / ifelse(!!den > 0, !!den, 1))
  if (!is.null(cap)) {
    ratio <- rlang::expr(pmin(!!ratio, !!cap))
  }
  finite_or_zero(rlang::expr(ifelse(!!den > 0, !!ratio, !!fallback)))
}

sum_expr <- function(cols) {
  Reduce(function(a, b) rlang::expr(!!a + !!b), rlang::syms(cols))
}

#' Engineered feature definitions
#'
#' Returns quosures, bound to the base environment, for use in
#' `recipes::step_mutate()` or `dplyr::mutate()`:
#'
#' * `util_latest`: latest bill over credit limit (`bill_amt1 / limit_bal`).
#' * `util_mean`: average of the six bills over the credit limit.
#' * `pay_ratio_latest`: September payment over the August bill
#'   (`pay_amt1 / bill_amt2`); a payment pays the previous statement.
#' * `pay_ratio_mean`: total of five payments over the five bills they pay.
#' * `n_months_delayed`: number of the six months with a payment delay
#'   (status 1 or more).
#' * `max_delay`: longest delay in months over the six months (0 if never late).
#' * `bill_trend`: least squares slope of the six bills (oldest to newest),
#'   as a share of the credit limit per month. Positive means debt is growing.
#'
#' Division rules: the credit limit is validated to be positive, but every
#' ratio still checks its denominator. When a bill is zero or negative (a
#' credit balance), there was nothing to pay, so the payment ratio is set to 1
#' ("paid in full"). Payment ratios are capped at 10. Any remaining
#' non-finite value becomes 0.
#'
#' @return A named list of quosures.
#' @export
credit_feature_exprs <- function() {
  bills <- paste0("bill_amt", 1:6)
  paid <- paste0("pay_amt", 1:5)
  paid_bills <- paste0("bill_amt", 2:6)
  status <- rlang::syms(paste0("pay_", 1:6))
  limit <- rlang::sym("limit_bal")

  delayed_terms <- lapply(status, function(s) rlang::expr(as.integer(!!s >= 1L)))
  n_delayed <- Reduce(function(a, b) rlang::expr(!!a + !!b), delayed_terms)

  # Least squares slope of the bills over t = 1..6, with t = 1 the oldest
  # month (bill_amt6): the sum of (t - 3.5) times the bill, divided by 17.5.
  weights <- c(2.5, 1.5, 0.5, -0.5, -1.5, -2.5) # for bill_amt1 .. bill_amt6
  trend_terms <- Map(function(w, b) rlang::expr(!!w * !!rlang::sym(b)), weights, bills)
  trend_num <- Reduce(function(a, b) rlang::expr(!!a + !!b), trend_terms)

  exprs <- list(
    util_latest = guarded_ratio(rlang::sym("bill_amt1"), limit, fallback = 0),
    util_mean = guarded_ratio(rlang::expr((!!sum_expr(bills)) / 6), limit, fallback = 0),
    pay_ratio_latest = guarded_ratio(
      rlang::sym("pay_amt1"), rlang::sym("bill_amt2"),
      fallback = 1, cap = payment_ratio_cap()
    ),
    pay_ratio_mean = guarded_ratio(
      sum_expr(paid), sum_expr(paid_bills),
      fallback = 1, cap = payment_ratio_cap()
    ),
    n_months_delayed = n_delayed,
    max_delay = rlang::expr(pmax(!!!status, 0L)),
    bill_trend = guarded_ratio(rlang::expr((!!trend_num) / 17.5), limit, fallback = 0)
  )
  lapply(exprs, rlang::new_quosure, env = rlang::base_env())
}

# Categorical columns are converted to factors with fixed levels, so a value
# never seen in training becomes NA instead of a new dummy column.
factor_exprs <- function() {
  lv <- category_levels()
  exprs <- lapply(names(lv), function(v) {
    rlang::expr(factor(!!rlang::sym(v), levels = !!lv[[v]]))
  })
  names(exprs) <- names(lv)
  lapply(exprs, rlang::new_quosure, env = rlang::base_env())
}

# Signed log transform for skewed money amounts (bills can be negative).
signed_log_exprs <- function() {
  cols <- c("limit_bal", paste0("bill_amt", 1:6), paste0("pay_amt", 1:6))
  exprs <- lapply(cols, function(v) {
    x <- rlang::sym(v)
    rlang::expr(sign(!!x) * log1p(abs(!!x)))
  })
  names(exprs) <- cols
  lapply(exprs, rlang::new_quosure, env = rlang::base_env())
}

#' Add engineered features to a data frame
#'
#' Applies [credit_feature_exprs()] with dplyr. The recipe uses the same
#' expressions, so values here match what the model sees.
#'
#' @param df Cleaned credit data.
#'
#' @return `df` with the engineered columns added.
#' @export
add_credit_features <- function(df) {
  dplyr::mutate(df, !!!credit_feature_exprs())
}

#' Preprocessing recipe
#'
#' Two variants share the same feature engineering:
#' * `"tree"` (random forest, xgboost): factors and dummy variables, no scaling.
#' * `"linear"` (glmnet): additionally a signed log transform of the money
#'   amounts and normalisation of all numeric predictors.
#'
#' The id column is not a predictor and is dropped if present.
#'
#' @param train Training data with a factor target (see [prepare_model_data()]).
#' @param type `"tree"` or `"linear"`.
#'
#' @return An unprepped `recipe`.
#' @export
credit_recipe <- function(train, type = c("tree", "linear")) {
  type <- match.arg(type)
  train <- train[, setdiff(names(train), "id"), drop = FALSE]
  rec <- recipes::recipe(default_next_month ~ ., data = train) |>
    recipes::step_mutate(!!!factor_exprs()) |>
    recipes::step_mutate(!!!credit_feature_exprs())
  if (type == "linear") {
    rec <- recipes::step_mutate(rec, !!!signed_log_exprs())
  }
  rec <- rec |>
    recipes::step_unknown(recipes::all_nominal_predictors(), new_level = "unseen") |>
    recipes::step_dummy(recipes::all_nominal_predictors()) |>
    recipes::step_zv(recipes::all_predictors())
  if (type == "linear") {
    rec <- recipes::step_normalize(rec, recipes::all_numeric_predictors())
  }
  rec
}

#' Names of the engineered features
#'
#' @return Character vector.
#' @export
engineered_feature_names <- function() {
  names(credit_feature_exprs())
}
