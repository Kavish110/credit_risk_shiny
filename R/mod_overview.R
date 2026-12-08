#' Overview tab UI
#'
#' @param id Module id.
#' @noRd
mod_overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::layout_column_wrap(
      width = 1 / 4, fill = FALSE,
      bslib::value_box(
        title = "Default rate (training data)", value = textOutput(ns("default_rate")),
        showcase = bsicons::bs_icon("exclamation-triangle"), theme = "warning"
      ),
      bslib::value_box(
        title = "Clients", value = textOutput(ns("n_clients")),
        showcase = bsicons::bs_icon("people"), theme = "secondary"
      ),
      bslib::value_box(
        title = "Best model", value = textOutput(ns("best_model")),
        showcase = bsicons::bs_icon("trophy"), theme = "primary"
      ),
      bslib::value_box(
        title = "Test ROC AUC", value = textOutput(ns("test_auc")),
        showcase = bsicons::bs_icon("bullseye"), theme = "success",
        p(textOutput(ns("test_auc_note"), inline = TRUE), class = "small mb-0")
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6), fill = FALSE,
      bslib::card(
        bslib::card_header("Business question"),
        p(
          strong("Which credit card clients are likely to default next month, and why?")
        ),
        p(
          "A bank wants to spot clients who will miss next month's payment early enough",
          "to act (call them, adjust limits, offer a payment plan). Missing a defaulter",
          "is expensive; a false alarm costs a phone call. This app shows the data, how",
          "well a model can rank clients by risk, how to pick a decision threshold that",
          "balances those costs, and why the model scores a client the way it does."
        ),
        p(
          "Default threshold:", strong(textOutput(ns("threshold"), inline = TRUE)),
          "chosen to minimise expected cost when a missed defaulter costs",
          strong(textOutput(ns("cost_ratio"), inline = TRUE)),
          "times a false alarm (adjustable on the Model performance tab)."
        )
      ),
      bslib::card(
        bslib::card_header("Dataset"),
        p(
          "UCI \"Default of Credit Card Clients\" (Yeh and Lien, 2009): 30,000 credit",
          "card holders in Taiwan, April to September 2005, with 23 attributes:"
        ),
        tags$ul(
          tags$li("Credit limit, sex, education, marital status and age"),
          tags$li("Repayment status for each of the last six months"),
          tags$li("Bill amount and payment amount for each of the last six months")
        ),
        p(
          "The target is whether the client defaulted on the next (October) payment.",
          "80% of clients are used for training and cross validation; 20% are held out",
          "and used once for the final test."
        ),
        p(textOutput(ns("split_note"), inline = TRUE), class = "muted-note")
      )
    ),
    bslib::card(
      bslib::card_header("Model comparison (5 fold cross validation on the training data)"),
      reactable::reactableOutput(ns("comparison")),
      bslib::card_footer(
        "ROC AUC measures ranking quality (higher is better); PR AUC focuses on the",
        "defaulters (higher is better); the Brier score measures probability accuracy",
        "(lower is better). The best model by ROC AUC is calibrated, thresholded and",
        "evaluated once on the test set."
      )
    )
  )
}

#' Model comparison as a display table
#'
#' @param comparison List of rows from the model metadata.
#'
#' @return A data frame.
#' @noRd
comparison_display <- function(comparison) {
  df <- dplyr::bind_rows(lapply(comparison, tibble::as_tibble))
  names_map <- c(
    glmnet = "Penalised logistic regression (glmnet)", ranger = "Random forest (ranger)",
    xgboost = "Gradient boosting (xgboost)"
  )
  tibble::tibble(
    Model = unname(names_map[df$model]),
    `ROC AUC` = sprintf("%.3f ± %.3f", df$roc_auc, df$roc_auc_se),
    `PR AUC` = sprintf("%.3f ± %.3f", df$pr_auc, df$pr_auc_se),
    `Brier score` = sprintf("%.4f", df$brier),
    `Best settings` = df$best_params
  )
}

#' Overview tab server
#'
#' @param id Module id.
#' @param app_data Data from [load_app_data()].
#' @noRd
mod_overview_server <- function(id, app_data) {
  moduleServer(id, function(input, output, session) {
    meta <- app_data$metadata
    output$default_rate <- renderText(fmt_pct(mean(app_data$train$default_next_month)))
    output$n_clients <- renderText(format(meta$n_train + meta$n_test, big.mark = ","))
    output$best_model <- renderText(model_display_name(meta$best_model))
    output$test_auc <- renderText(sprintf("%.3f", meta$test_metrics$roc_auc))
    output$test_auc_note <- renderText(
      sprintf("Cross validation: %.3f", meta$cv_metrics$roc_auc)
    )
    output$threshold <- renderText(sprintf("%.2f", meta$threshold))
    output$cost_ratio <- renderText(format(meta$cost_ratio))
    output$split_note <- renderText(sprintf(
      "Training: %s clients. Test: %s clients. Model trained %s.",
      format(meta$n_train, big.mark = ","), format(meta$n_test, big.mark = ","), meta$trained_at
    ))
    output$comparison <- reactable::renderReactable(friendly(
      {
        reactable::reactable(
          comparison_display(meta$model_comparison),
          compact = TRUE, striped = TRUE,
          columns = list(`Best settings` = reactable::colDef(minWidth = 260))
        )
      },
      "The model comparison table could not be shown."
    ))
  })
}

#' Readable model name
#'
#' @param model Engine name.
#' @noRd
model_display_name <- function(model) {
  c(glmnet = "Logistic regression", ranger = "Random forest", xgboost = "XGBoost")[[model]]
}
