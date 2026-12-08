# Tiny hand-built data in the raw spreadsheet format, used by the data and
# feature tests. Values are chosen so every recoding branch is exercised.
make_raw_fixture <- function() {
  n <- 8
  raw <- tibble::tibble(
    ID = seq_len(n),
    LIMIT_BAL = c(20000, 120000, 90000, 50000, 50000, 50000, 500000, 100000),
    SEX = c(2, 2, 2, 2, 1, 1, 1, 2),
    EDUCATION = c(2, 2, 2, 1, 3, 0, 5, 6),
    MARRIAGE = c(1, 2, 2, 1, 1, 0, 3, 2),
    AGE = c(24, 26, 34, 37, 57, 37, 29, 23),
    PAY_0 = c(2, -1, 0, 0, -1, 0, 0, -2),
    PAY_2 = c(2, 2, 0, 0, 0, 0, 0, -2),
    PAY_3 = c(-1, 0, 0, 0, -1, 0, 0, -2),
    PAY_4 = c(-1, 0, 0, 0, 0, 0, 0, -2),
    PAY_5 = c(-2, 0, 0, 0, 0, 0, 0, -2),
    PAY_6 = c(-2, 2, 0, 0, 0, 0, 0, -2)
  )
  for (i in 1:6) raw[[paste0("BILL_AMT", i)]] <- c(3913, 2682, 29239, 46990, 8617, 64400, 0, -159)
  for (i in 1:6) raw[[paste0("PAY_AMT", i)]] <- c(0, 1000, 1518, 2000, 2000, 2500, 0, 380)
  raw[["default payment next month"]] <- c(1, 1, 0, 0, 0, 0, 0, 1)
  raw
}

make_clean_fixture <- function() {
  creditriskshiny::clean_credit_data(make_raw_fixture())
}

# Synthetic cleaned data with real signal (late payers default more), large
# enough to fit small models quickly in tests.
make_synthetic_clean <- function(n = 300, seed = 123) {
  withr::with_seed(seed, {
    pay_1 <- sample(c(-2L, -1L, 0L, 1L, 2L, 3L), n, replace = TRUE, prob = c(1, 2, 5, 1.2, 1, 0.3))
    limit <- sample(seq(10000, 500000, by = 10000), n, replace = TRUE)
    lp <- -1.6 + 0.9 * pmax(pay_1, 0) - 0.000002 * limit
    y <- stats::rbinom(n, 1, stats::plogis(lp))
    df <- tibble::tibble(
      id = seq_len(n),
      limit_bal = limit,
      sex = sample(c("male", "female"), n, replace = TRUE),
      education = sample(c("graduate_school", "university", "high_school", "other"), n,
        replace = TRUE, prob = c(3, 4, 2, 0.3)
      ),
      marriage = sample(c("married", "single", "other"), n, replace = TRUE, prob = c(4, 5, 0.3)),
      age = sample(21:70, n, replace = TRUE),
      pay_1 = pay_1
    )
    for (i in 2:6) df[[paste0("pay_", i)]] <- pmin(pmax(pay_1 + sample(-1:1, n, TRUE), -2L), 8L)
    base_bill <- stats::runif(n, 0, 1) * limit
    for (i in 1:6) df[[paste0("bill_amt", i)]] <- round(base_bill * stats::runif(n, 0.8, 1.1))
    for (i in 1:6) df[[paste0("pay_amt", i)]] <- round(stats::runif(n, 0, 0.2) * base_bill)
    df$default_next_month <- as.integer(y)
    df
  })
}
