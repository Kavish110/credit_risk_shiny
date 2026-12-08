#' Read the model card for display
#'
#' @param path Path to `MODEL_CARD.md`.
#'
#' @return HTML, or a short note if the file is missing.
#' @noRd
model_card_html <- function(path = file.path(project_root(), "MODEL_CARD.md")) {
  if (!file.exists(path)) {
    return(p("The model card (MODEL_CARD.md) is not available in this deployment."))
  }
  shiny::markdown(readLines(path, warn = FALSE, encoding = "UTF-8"))
}

about_methodology <- function() {
  c(
    "Download the UCI data, check its checksum and validate it with pointblank rules.",
    "Split once into 80% training and 20% test, stratified on the outcome.",
    paste(
      "Explore the training data only and engineer features: utilisation,",
      "payment ratios, months delayed, bill trend."
    ),
    paste(
      "Tune penalised logistic regression, random forest and XGBoost with",
      "5 fold cross validation."
    ),
    "Pick the best model by ROC AUC; test whether calibration lowers the Brier score.",
    "Choose the threshold that minimises expected cost on out of fold predictions.",
    "Fit on all training data, evaluate once on the test set, pin the model with vetiver.",
    "Explain it with DALEX: permutation importance, partial dependence, break-down."
  )
}

about_limitations <- function() {
  c(
    paste(
      "The data is from one Taiwanese bank in 2005; behaviour and lending rules",
      "differ today and elsewhere."
    ),
    "Six months of history only; no income, employment or other debts.",
    "Several category codes are undocumented and were grouped as \"other\".",
    paste(
      "Sex, age, education and marital status are used as inputs. Many jurisdictions",
      "restrict their use in credit decisions; see the fairness check in the model card."
    ),
    "The cost ratio is an assumption; the right threshold depends on the bank's real costs.",
    paste(
      "Explanations describe the model, not causes: changing an attribute in real life",
      "may not change the risk."
    )
  )
}

#' About tab UI
#'
#' @param id Module id.
#' @noRd
mod_about_ui <- function(id) {
  ns <- NS(id)
  has_eda <- file.exists(project_path("reports", "eda.html"))
  bslib::layout_columns(
    col_widths = c(5, 7), fill = FALSE,
    tagList(
      bslib::card(
        bslib::card_header("Methodology"),
        tags$ol(lapply(about_methodology(), tags$li)),
        p(
          class = "muted-note",
          "The whole pipeline is a targets project: one call to tar_make() rebuilds it.",
          "This app never trains models."
        )
      ),
      bslib::card(
        bslib::card_header("Limitations"),
        tags$ul(lapply(about_limitations(), tags$li))
      ),
      bslib::card(
        bslib::card_header("Links"),
        tags$ul(
          if (has_eda) {
            tags$li(tags$a(
              href = "reports/eda.html", target = "_blank", "Exploratory analysis report"
            ))
          },
          if (file.exists(project_path("reports", "data_validation.html"))) {
            tags$li(tags$a(
              href = "reports/data_validation.html", target = "_blank", "Data validation report"
            ))
          },
          tags$li(tags$a(
            href = "https://archive.ics.uci.edu/dataset/350/default+of+credit+card+clients",
            target = "_blank", "Dataset on the UCI Machine Learning Repository"
          ))
        )
      )
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header("Model card"),
      bslib::card_body(model_card_html(), max_height = "900px")
    )
  )
}
