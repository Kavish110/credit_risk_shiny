# Model card: credit card default model

**Model:** gradient boosted trees (XGBoost) in a tidymodels workflow, pinned with vetiver as `credit_default_model` in `models/`.
**Version date:** 8 December 2026 (training run of the targets pipeline).
**Owner:** Kavish Patel. Portfolio project; not used for real lending decisions.

## Intended use

- **Purpose:** estimate the probability that a credit card client misses next month's payment, and flag clients for review when that probability is above a cost-based threshold.
- **Intended users:** credit risk analysts who want to prioritise outreach (a call, a payment plan, a limit review).
- **Not intended for:** automatically declining credit, setting prices, or any decision about a person without human review. The model has not been validated for any population other than the one below.

## Data

- **Source:** UCI Machine Learning Repository, [Default of Credit Card Clients](https://archive.ics.uci.edu/dataset/350/default+of+credit+card+clients) (Yeh and Lien, 2009). 30,000 credit card clients of one Taiwanese bank, April to September 2005.
- **Inputs (23):** credit limit, sex, education, marital status, age, repayment status for each of the last 6 months, bill amount for each of the last 6 months, payment amount for each of the last 6 months.
- **Target:** default on the October 2005 payment (22.1% of clients).
- **Cleaning:** undocumented education codes (0, 5, 6) and code 4 are grouped as "other"; marital status code 0 is grouped with 3 as "other"; `PAY_0` is renamed `pay_1` so all monthly columns are numbered 1 (September) to 6 (April). Every rule is checked with pointblank (see `reports/data_validation.html`).
- **Split:** 80% training (23,999 clients) and 20% test (6,001 clients), stratified on the target with a fixed seed. Exploration, feature engineering, tuning, calibration and threshold choice used the training split only. The test split was used once, for the final numbers below.
- **Engineered features:** credit utilisation (latest and average bill over limit), payment ratios (payment over the previous bill, set to 1 when there was nothing to pay, capped at 10), number of months with a payment delay, longest delay, and bill trend (slope of the six bills as a share of the limit).

## Model selection

Three models were tuned with 5 fold stratified cross validation on the training split:

| Model | CV ROC AUC | CV PR AUC | CV Brier score |
|---|---|---|---|
| XGBoost (30 candidates) | **0.787** ± 0.003 | **0.561** ± 0.009 | **0.1336** |
| Random forest, ranger (20 candidates) | 0.783 ± 0.003 | 0.558 ± 0.007 | 0.1345 |
| Penalised logistic regression, glmnet (30 candidates, baseline) | 0.764 ± 0.003 | 0.512 ± 0.007 | 0.1403 |

XGBoost had the best ROC AUC (the primary metric). Its settings: 782 trees, depth 8, learning rate 0.0073, 9 variables per split, minimum node size 77, 91% row sampling.

**Calibration.** Logistic and isotonic calibration were compared with resampling (`probably::cal_validate_*`). Neither lowered the cross validated Brier score (none 0.1336, logistic 0.1337, isotonic 0.1341), so the raw probabilities are used. The calibration plot in the app shows predicted and observed default rates agreeing closely across the range.

## Threshold choice and cost assumption

- **Assumption:** missing a defaulter (false negative) costs **5 times** as much as a false alarm (false positive). This is a placeholder for the bank's real costs; it is configurable in `inst/golem-config.yml` and live in the app.
- **Method:** the threshold from 0.01 to 0.99 that minimises expected cost on the out of fold cross validation predictions. The test set was not used.
- **Result:** threshold **0.16**. This matches the theoretical optimum for well calibrated probabilities, 1 / (1 + 5) ≈ 0.167.
- In the app, a slider changes the cost ratio and shows the new recommended threshold and expected cost. For example, a ratio of 10 gives a threshold of 0.08.

## Performance

Evaluated once on the held-out test set (6,001 clients) and compared with cross validation:

| Metric | Cross validation (out of fold) | Test |
|---|---|---|
| ROC AUC | 0.787 | **0.785** |
| PR AUC | 0.560 | **0.565** |
| Brier score | 0.1336 | **0.1325** |
| Recall at 0.16 (defaulters caught) | 77.8% | **78.8%** |
| Precision at 0.16 (flags that default) | 36.4% | **36.7%** |
| Specificity at 0.16 | 61.3% | **61.4%** |
| Clients flagged | 47.4% | **47.5%** |
| Expected cost per client (false alarm = 1) | 0.546 | **0.535** |

Test results are in line with cross validation, so there is no sign of overfitting or leakage. The pipeline stops if any ROC AUC is above 0.95.

On the test set the model catches 1,047 of 1,328 defaulters and raises 1,803 false alarms among 4,673 non-defaulters. For comparison, flagging nobody would cost 1.106 per client and flagging everyone 0.779; the model's 0.535 is about half the cost of doing nothing.

**What drives the predictions** (permutation importance, drop in ROC AUC): repayment status in September (0.074) is by far the most important input, then credit limit (0.032), the September bill (0.027), the August bill and the August repayment status (0.014 each). Sex (0.001), age (0.002) and education (0.002) matter least.

## Fairness check

Test set, threshold 0.16. FNR = share of actual defaulters the model misses; FPR = share of non-defaulters it flags.

| Group | Clients | Default rate | Mean prediction | Flagged | FNR | FPR |
|---|---|---|---|---|---|---|
| Female | 3,598 | 20.2% | 21.2% | 45.5% | 21.0% | 37.1% |
| Male | 2,403 | 25.0% | 23.7% | 50.4% | 21.3% | 41.0% |
| Age 25 and under | 754 | 25.7% | 27.0% | 58.8% | 15.5% | 49.8% |
| Age 26-35 | 2,618 | 19.4% | 20.2% | 42.6% | 22.8% | 34.3% |
| Age 36-45 | 1,711 | 22.3% | 22.0% | 46.6% | 21.7% | 37.5% |
| Age 46-55 | 747 | 26.6% | 24.3% | 53.8% | 22.1% | 45.1% |
| Age 56+ | 171 | 26.3% | 25.4% | 53.8% | 17.8% | 43.7% |
| Graduate school | 2,139 | 19.0% | 18.9% | 40.8% | 26.0% | 33.0% |
| University | 2,805 | 23.4% | 23.9% | 51.6% | 17.4% | 42.1% |
| High school | 953 | 26.9% | 25.1% | 51.6% | 21.9% | 41.9% |
| Other education | 104 | 8.7% | 18.1% | 36.5% | 55.6% | 35.8% |

Observations:

- **Sex:** miss rates are almost equal (21.0% vs 21.3%). Men are flagged more often, partly because they default more often (25.0% vs 20.2%); their false alarm rate is 4 points higher.
- **Age:** clients 25 and under have the highest false alarm rate (49.8%, against 34.3% for ages 26-35). Young clients would bear more unnecessary reviews.
- **Education:** the "other" group is small (104 clients, 9 defaulters), so its 55.6% miss rate rests on 5 missed clients and is not reliable. The model also over-predicts risk for this group (18.1% predicted against 8.7% observed).
- Sex, age, education and marital status are model inputs. They contribute little to accuracy (see importance above). Removing them and re-checking these tables would be the first step before any real use, along with a legal review of the attributes allowed in credit decisions in the relevant jurisdiction.

## Known limitations

- **Old, single-source data:** one bank, one country, six months in 2005. Lending rules, products and customer behaviour have changed. Do not assume the model works elsewhere without retraining and validation.
- **Short history and missing context:** no income, employment, other debts or longer payment history.
- **Undocumented codes:** repayment statuses -2 and 0 and several education and marital status codes are not documented in the source and were interpreted or grouped.
- **Cost ratio is an assumption:** the threshold should be set from the bank's actual costs of missed defaults and of reviews.
- **Explanations describe the model, not causes.** A client's break-down shows what the model responds to; changing an attribute in real life may not change the risk.
- **No monitoring yet:** a production version would need drift monitoring on inputs and on the default rate, plus regular re-validation.

## Reproducibility

`renv::restore()` then `targets::tar_make()` rebuilds everything from the raw download: validation, split, models, calibration check, threshold, test evaluation, pinned model and explanations. All random seeds are in `inst/golem-config.yml`. Result files: `reports/model_comparison.csv`, `reports/calibration_comparison.csv`, `reports/final_metrics.csv`, `reports/fairness_test.csv`.
