# A tiny hand-built data frame where every engineered value can be worked out
# by hand, including the edge cases (zero and negative bills, zero limit).
make_feature_fixture <- function() {
  df <- tibble::tibble(
    id = 1:4,
    limit_bal = c(100000, 50000, 20000, 0),
    sex = c("male", "female", "female", "male"),
    education = c("university", "graduate_school", "other", "high_school"),
    marriage = c("single", "married", "other", "single"),
    age = c(30L, 40L, 50L, 25L),
    pay_1 = c(0L, 2L, -2L, 1L),
    pay_2 = c(0L, 3L, -2L, -1L),
    pay_3 = c(-1L, 0L, -2L, 1L),
    pay_4 = c(0L, 1L, -2L, 0L),
    pay_5 = c(0L, 0L, -2L, 0L),
    pay_6 = c(0L, -1L, -2L, 0L),
    default_next_month = c(0L, 1L, 0L, 1L)
  )
  # client 1: bills grow by 10k a month, oldest (bill_amt6) = 10k
  # client 2: flat bills of 25k
  # client 3: no bills at all
  # client 4: credit balances (negative bills) and a zero limit
  bills <- rbind(
    c(60000, 50000, 40000, 30000, 20000, 10000),
    rep(25000, 6),
    rep(0, 6),
    rep(-100, 6)
  )
  pays <- rbind(
    c(50000, 0, 0, 0, 0, 0),
    rep(1000, 6),
    rep(0, 6),
    rep(500, 6)
  )
  for (i in 1:6) {
    df[[paste0("bill_amt", i)]] <- bills[, i]
    df[[paste0("pay_amt", i)]] <- pays[, i]
  }
  df
}

test_that("add_credit_features computes utilisation", {
  f <- add_credit_features(make_feature_fixture())
  expect_equal(f$util_latest, c(0.6, 0.5, 0, 0))
  expect_equal(f$util_mean, c(35000 / 100000, 0.5, 0, 0))
})

test_that("payment ratios handle zero and negative bills and are capped", {
  f <- add_credit_features(make_feature_fixture())
  # client 1: 50000 / 50000; client 2: 1000 / 25000
  expect_equal(f$pay_ratio_latest[1:2], c(1, 0.04))
  # client 3: bill of 0 -> nothing owed -> 1; client 4: credit balance -> 1
  expect_equal(f$pay_ratio_latest[3:4], c(1, 1))
  expect_equal(f$pay_ratio_mean, c(50000 / 150000, 5000 / 125000, 1, 1))

  big <- make_feature_fixture()
  big$pay_amt1[2] <- 1e7
  expect_equal(add_credit_features(big)$pay_ratio_latest[2], payment_ratio_cap())
})

test_that("delay counts and maximum delay use status >= 1 only", {
  f <- add_credit_features(make_feature_fixture())
  expect_equal(f$n_months_delayed, c(0L, 3L, 0L, 2L))
  expect_equal(f$max_delay, c(0L, 3L, 0L, 1L))
})

test_that("bill trend is the least squares slope as a share of the limit", {
  f <- add_credit_features(make_feature_fixture())
  # client 1 grows 10k a month on a 100k limit
  expect_equal(f$bill_trend[1], 0.1)
  expect_equal(f$bill_trend[2], 0)
  # zero limit falls back to 0 rather than Inf
  expect_equal(f$bill_trend[4], 0)
  # cross-check against lm() for client 1
  y <- rev(unlist(make_feature_fixture()[1, paste0("bill_amt", 1:6)]))
  expect_equal(unname(coef(lm(y ~ seq_along(y)))[2]) / 100000, f$bill_trend[1])
})

test_that("engineered features are always finite", {
  f <- add_credit_features(make_feature_fixture())
  vals <- as.matrix(f[engineered_feature_names()])
  expect_true(all(is.finite(vals)))
})

test_that("tree recipe preps, bakes and creates dummies without scaling", {
  train <- prepare_model_data(make_feature_fixture())
  rec <- recipes::prep(credit_recipe(train, "tree"))
  baked <- recipes::bake(rec, new_data = NULL)
  expect_false("id" %in% names(baked))
  expect_true(all(engineered_feature_names() %in% names(baked)))
  expect_true(any(startsWith(names(baked), "sex_")))
  expect_false(any(c("sex", "education", "marriage") %in% names(baked)))
  # tree variant keeps raw scale
  expect_equal(baked$limit_bal, train$limit_bal)
  num <- as.matrix(baked[vapply(baked, is.numeric, logical(1))])
  expect_true(all(is.finite(num)))
})

test_that("linear recipe log transforms and normalises", {
  train <- prepare_model_data(make_feature_fixture())
  rec <- recipes::prep(credit_recipe(train, "linear"))
  baked <- recipes::bake(rec, new_data = NULL)
  expect_equal(mean(baked$age), 0, tolerance = 1e-8)
  expect_equal(stats::sd(baked$age), 1, tolerance = 1e-8)
  expect_equal(mean(baked$util_latest), 0, tolerance = 1e-8)
})

test_that("unseen category values do not break baking", {
  train <- prepare_model_data(make_feature_fixture())
  rec <- recipes::prep(credit_recipe(train, "tree"))
  new <- make_feature_fixture()[1, ]
  new$education <- "phd"
  baked <- recipes::bake(rec, new_data = prepare_model_data(new))
  expect_equal(nrow(baked), 1)
  edu_cols <- grep("^education_", names(baked), value = TRUE)
  expect_true(all(unlist(baked[1, edu_cols]) == 0))
})

test_that("feature quosures only need base R", {
  q <- credit_feature_exprs()
  expect_true(all(vapply(q, function(x) identical(rlang::quo_get_env(x), baseenv()), logical(1))))
})
