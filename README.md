# Credit default risk: from raw data to an explainable Shiny app

An end-to-end credit risk project in R. It predicts which credit card clients
will miss next month's payment, picks a decision threshold from the cost of
each kind of mistake, explains the model, and serves everything in a Shiny app.
The whole workflow is a reproducible `targets` pipeline, tested and packaged
with Docker.

![Overview tab](screenshots/01_overview.png)

## Problem

A bank wants to identify, a month ahead, the credit card clients who are likely
to default, so it can act early with a call, a payment plan or a limit review.
The two possible mistakes do not cost the same:

- **Missed defaulter (false negative):** the bank loses the unpaid balance.
- **False alarm (false positive):** the bank spends a review on a client who
  would have paid.

This project assumes a missed defaulter costs **5 times** as much as a false
alarm. The ratio is set in the config file, and you can change it with a
slider in the app.

Questions the project answers:

1. How well can six months of billing and repayment history rank clients by risk?
2. Which threshold minimises the expected cost, and what does it catch?
3. Why does the model score a given client the way it does?

**Data:** UCI [Default of Credit Card Clients](https://archive.ics.uci.edu/dataset/350/default+of+credit+card+clients)
(Yeh and Lien, 2009). It covers 30,000 clients of a Taiwanese bank, April to
September 2005, with 23 attributes. The target is `default_next_month`
(22.1% positive).

**Metrics:**
- **Primary:** ROC AUC.
- **Secondary:** PR AUC, Brier score, and recall at the chosen threshold.

## Results

| | Cross validation (training data) | Held-out test (6,001 clients) |
|---|---|---|
| ROC AUC | 0.787 | **0.785** |
| PR AUC | 0.560 | **0.565** |
| Brier score | 0.1336 | **0.1325** |
| Recall at threshold 0.16 | 77.8% | **78.8%** |
| Precision at threshold 0.16 | 36.4% | **36.7%** |
| Expected cost per client (false alarm = 1) | 0.546 | **0.535** |

- **Model:** XGBoost had the highest cross validated ROC AUC (0.787), ahead of
  a random forest (0.783) and a penalised logistic regression baseline
  (0.764).
- **Calibration:** logistic and isotonic calibration did not improve the
  Brier score, so the model's raw probabilities are used.
- **Threshold:** 0.16, chosen on out-of-fold predictions only. This matches
  the theoretical optimum of 1 / (1 + 5).
- **Business outcome:** on the test set the model catches 1,047 of 1,328
  defaulters (78.8%). Its expected cost is 0.535 per client, against 1.106
  for flagging nobody and 0.779 for flagging everyone.
- **Generalisation:** test results match cross validation. No ROC AUC is close
  to the leakage alarm the pipeline enforces (0.95).
- **Drivers:** the September repayment status matters most by a wide margin,
  followed by the credit limit and recent bill amounts. Sex, age and
  education matter least.
- **Fairness:** the fairness check (by sex, age band and education) found
  that clients aged 25 and under get the most false alarms (49.8%, against
  34.3% for ages 26-35).

[MODEL_CARD.md](MODEL_CARD.md) has the full results, the fairness tables and
the limitations. [reports/eda.html](reports/eda.html) has the exploratory
analysis.

## Architecture

```mermaid
flowchart LR
  subgraph pipeline["targets pipeline (pipeline/_targets.R)"]
    direction TB
    raw["UCI .xls download<br/>MD5 checksum"] --> clean["clean + pointblank<br/>validation"]
    clean --> split["80/20 stratified split<br/>(parquet)"]
    split --> eda["EDA report<br/>(Quarto)"]
    split --> recipes["recipes<br/>feature engineering"]
    recipes --> tune["5-fold CV tuning<br/>glmnet · ranger · xgboost"]
    tune --> best["best model by ROC AUC<br/>calibration check"]
    best --> thr["cost-based threshold<br/>(out-of-fold only)"]
    thr --> test["one test evaluation<br/>+ fairness table"]
    test --> pin["vetiver pin<br/>+ metadata"]
    pin --> dalex["DALEX importance<br/>+ partial dependence"]
  end

  subgraph artefacts["artefacts"]
    direction TB
    models[("models/<br/>pins board")]
    data[("data/<br/>parquet")]
    reports[("reports/<br/>HTML, CSV")]
  end

  pin --> models
  split --> data
  test --> data
  dalex --> data
  eda --> reports
  test --> reports

  subgraph app["golem Shiny app (bslib)"]
    direction TB
    ov["Overview"]
    ex["Explore"]
    perf["Model performance"]
    pred["Predict<br/>single + batch CSV"]
    expl["Explain"]
    ab["About"]
  end

  models --> app
  data --> app
  reports --> app
  app --> docker["Docker image<br/>rocker/shiny 4.6.2"]
```

- **Pipeline vs app:** the pipeline does all the computing. The app only reads
  the pinned model and the precomputed predictions and explanations. It never
  trains a model; the only things it computes live are new scores and their
  break-down explanations.
- **Logic layout:** the logic lives in small, tested functions in `R/fct_*.R`
  and `R/utils_*.R`. The Shiny modules (`R/mod_*.R`) only wire them to
  inputs and outputs.
- **Settings:** paths, seeds and modelling settings are all in one file,
  `inst/golem-config.yml`.

## The app

| Tab | What it shows |
|---|---|
| **Overview** | Headline numbers, the business question and the model comparison |
| **Explore** | Training clients filtered by sex, education, marital status, age, limit and repayment status; default rate by segment; searchable table |
| **Model performance** | ROC, precision-recall, calibration and cost curves; cost-ratio and threshold sliders with the recommended threshold and confusion matrix |
| **Predict** | Score one client from a form (with input validation) and see a break-down of the score, or upload a CSV of clients, check it and download the scores |
| **Explain** | Permutation importance and partial dependence for any attribute |
| **About** | Methodology, limitations, the model card and links to the reports |

| | |
|---|---|
| ![Explore](screenshots/02_explore.png) | ![Model performance](screenshots/03_model_performance.png) |
| ![Predict](screenshots/04_predict.png) | ![Explain](screenshots/05_explain.png) |

![About](screenshots/06_about.png)

The app has a light and dark mode (toggle at the top right).

## Reproduce it

Requirements:
- R 4.6 and Quarto 1.5 or later.
- About 10 minutes for the first build: the 30 xgboost and 20 ranger
  candidates are tuned in parallel on all but one core.

```r
# 1. install the locked package versions
renv::restore()

# 2. run the whole pipeline: download, validate, split, EDA report, tune,
#    calibrate, threshold, test, pin, explain
targets::tar_make()
targets::tar_visnetwork(targets_only = TRUE)   # view the pipeline graph

# 3. start the app
pkgload::load_all()
run_app()
```

- **Download and checksum:** the raw file is downloaded into `data_raw/` once
  and checked against `pipeline/raw_data.md5`.
- **Workers:** set `CREDITRISK_WORKERS` to limit the number of parallel
  workers.
- **Reruns:** rerunning `tar_make()` only rebuilds what changed.

Run the tests:

```r
Sys.setenv(NOT_CRAN = "true")
pkgload::load_all()
testthat::test_dir("tests/testthat")              # unit and module tests
testthat::test_dir("tests/shinytest2/testthat")   # browser tests (need step 2 and Chrome)
```

```bash
Rscript dev/coverage.R      # coverage report -> coverage/coverage.md
Rscript dev/style_lint.R    # styler + lintr
NOT_CRAN=true Rscript dev/screenshots.R   # refresh the README screenshots
```

Run it in Docker (after step 2):

```bash
docker build --platform linux/amd64 -t creditriskshiny .
docker run --rm -p 3838:3838 creditriskshiny     # http://localhost:3838
```

[DEPLOYMENT.md](DEPLOYMENT.md) covers shinyapps.io, Posit Connect Cloud and
container hosts.

## Project layout

```
R/                  app package (golem): fct_* logic, utils_* helpers, mod_* Shiny modules
inst/golem-config.yml   paths, seeds and modelling settings (single config file)
pipeline/_targets.R     targets pipeline; raw_data.md5 checksum
reports/            EDA (Quarto), data validation report, result CSVs
tests/testthat/     unit tests and shiny::testServer() module tests
tests/shinytest2/   end-to-end browser tests and CSV fixtures
coverage/           saved coverage report
dev/                style/lint, coverage and screenshot scripts
Dockerfile, .github/workflows/ci.yml, DEPLOYMENT.md
MODEL_CARD.md       intended use, metrics, threshold, fairness, limitations
```

## Testing and quality

- **Unit tests:** every function in `fct_*` and `utils_*` is tested with
  hand-built and synthetic fixtures (359 checks together with the module
  tests). They include an end-to-end mini
  pipeline: tune, calibrate, pin, load and score.
- **Module tests:** `shiny::testServer()` tests cover all six module servers
  and `app_server`.
- **Browser tests:** shinytest2 covers app load, filtering on Explore, a
  single prediction, and a batch upload with a good file and a malformed one
  (non-numeric age, unknown education, missing column).
- **Coverage:** 97.8% of non-UI code ([coverage/coverage.md](coverage/coverage.md)).
- **Style:** tidyverse style (styler) with zero lintr warnings.
- **CI:** GitHub Actions runs lint, the tests and a Docker build on every push.

## Limitations

- **Data age:** the data is from one bank, one country and six months in
  2005. The model should not be used elsewhere without retraining and
  validation.
- **Missing context:** there is no income, employment, other debt or longer
  history. Several category codes are undocumented and were grouped as
  "other".
- **Cost ratio:** the 5:1 ratio is an assumption. The right threshold depends
  on the bank's real costs.
- **Protected attributes:** sex, age, education and marital status are inputs.
  They add little accuracy, and young clients receive more false alarms.
  Before any real use they should be removed and the fairness check repeated,
  with a legal review.
- **Explanations:** they describe what the model responds to, not what causes
  default.

## Next steps

- Retrain without the protected attributes, then compare accuracy and the
  fairness tables.
- Add monotonic constraints (risk should not fall as payment delays grow) and
  check the partial dependence plots again.
- Add drift monitoring on the inputs and the default rate, using vetiver's
  monitoring functions on new monthly data.
- Move the pins board to remote storage, so the app and the pipeline can be
  deployed separately and updated without rebuilding the image.
- Estimate the cost ratio from real loss and review-cost data, and report the
  expected cost in currency.

## Licence

MIT. The dataset is from the UCI Machine Learning Repository (CC BY 4.0).
