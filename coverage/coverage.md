# Test coverage (non-UI code)

Generated 2026-12-08 15:57 MST by `dev/coverage.R`.

**Overall: 97.8%** of 1413 measured lines.

Excluded UI builders: `mod_*_ui()`, `app_ui()`, `app_theme()`,
`golem_add_external_resources()`, `about_methodology()`, `about_limitations()`.

| File | Lines | Covered | % |
|---|---:|---:|---:|
| R/app_config.R | 6 | 1 | 16.7 |
| R/app_server.R | 6 | 6 | 100.0 |
| R/fct_data.R | 128 | 120 | 93.8 |
| R/fct_explain.R | 168 | 166 | 98.8 |
| R/fct_features.R | 57 | 57 | 100.0 |
| R/fct_models.R | 252 | 248 | 98.4 |
| R/fct_scoring.R | 107 | 107 | 100.0 |
| R/mod_about.R | 3 | 3 | 100.0 |
| R/mod_explain.R | 19 | 19 | 100.0 |
| R/mod_explore.R | 96 | 95 | 99.0 |
| R/mod_overview.R | 30 | 30 | 100.0 |
| R/mod_performance.R | 87 | 87 | 100.0 |
| R/mod_predict.R | 127 | 119 | 93.7 |
| R/run_app.R | 13 | 11 | 84.6 |
| R/utils_app.R | 36 | 36 | 100.0 |
| R/utils_config.R | 25 | 24 | 96.0 |
| R/utils_plots.R | 253 | 253 | 100.0 |

## Uncovered lines

| File | Line | Function |
|---|---:|---|
| R/app_config.R | 43 | get_golem_config |
| R/app_config.R | 44 | get_golem_config |
| R/app_config.R | 45 | get_golem_config |
| R/app_config.R | 46 | get_golem_config |
| R/app_config.R | 47 | get_golem_config |
| R/fct_data.R | 72 | download_raw_data |
| R/fct_data.R | 73 | download_raw_data |
| R/fct_data.R | 74 | download_raw_data |
| R/fct_data.R | 76 | download_raw_data |
| R/fct_data.R | 119 | read_raw_data |
| R/fct_data.R | 328 | export_validation_report |
| R/fct_data.R | 329 | export_validation_report |
| R/fct_data.R | 330 | export_validation_report |
| R/fct_explain.R | 64 | build_explainer |
| R/fct_explain.R | 170 | compute_partial_dependence |
| R/fct_models.R | 59 | with_workers |
| R/fct_models.R | 60 | with_workers |
| R/fct_models.R | 619 | prediction_frame |
| R/fct_models.R | 621 | prediction_frame |
| R/mod_explore.R | 165 | mod_explore_server |
| R/mod_predict.R | 211 | mod_predict_server |
| R/mod_predict.R | 216 | mod_predict_server |
| R/mod_predict.R | 217 | mod_predict_server |
| R/mod_predict.R | 218 | mod_predict_server |
| R/mod_predict.R | 256 | mod_predict_server |
| R/mod_predict.R | 257 | mod_predict_server |
| R/mod_predict.R | 258 | mod_predict_server |
| R/mod_predict.R | 259 | mod_predict_server |
| R/run_app.R | 24 | run_app |
| R/run_app.R | 31 | run_app |
| R/utils_config.R | 17 | config_file |
