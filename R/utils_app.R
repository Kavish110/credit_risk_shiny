# App-level helpers: loading artefacts once at startup, friendly error
# handling and plotly styling.

#' Load everything the app needs
#'
#' Called once when the app starts (outside any reactive context). The app
#' never trains models: it only reads the processed data, predictions and
#' explanations written by the targets pipeline and the pinned model.
#'
#' @param explainer_rows Rows sampled from the training data as the DALEX
#'   reference data for local explanations.
#'
#' @return A list with `train`, `oof_preds`, `test_preds`, `importance`,
#'   `pdp`, `bundle`, `explainer` and `metadata`.
#' @export
load_app_data <- function(explainer_rows = 500) {
  bundle <- load_model_bundle()
  train <- read_processed("train")
  explainer <- build_explainer(bundle, train, n = explainer_rows)
  list(
    train = train,
    oof_preds = read_processed("oof_predictions"),
    test_preds = read_processed("test_predictions"),
    importance = read_processed("explain_importance"),
    pdp = read_processed("explain_pdp"),
    bundle = bundle,
    explainer = explainer,
    metadata = bundle$metadata
  )
}

#' Run an expression and turn errors into a friendly message
#'
#' The original error is written to the R console for the developer; the user
#' only sees `message`. Use inside render functions.
#'
#' @param expr Expression to evaluate.
#' @param message Text shown to the user if `expr` fails.
#'
#' @return The value of `expr`.
#' @export
friendly <- function(expr, message = "Something went wrong while drawing this output.") {
  tryCatch(
    expr,
    shiny.silent.error = function(e) stop(e),
    error = function(e) {
      if (inherits(e, "shiny.custom.error") || inherits(e, "validation")) stop(e)
      warning("[creditriskshiny] ", conditionMessage(e), call. = FALSE)
      shiny::validate(shiny::need(FALSE, message))
    }
  )
}

#' Plotly layout that follows the app's light or dark mode
#'
#' @param p A plotly object.
#' @param dark Logical, dark mode on.
#' @param xaxis,yaxis Axis settings, merged into the themed defaults.
#' @param ... Further arguments to `plotly::layout()`.
#'
#' @return The plotly object.
#' @export
plotly_theme <- function(p, dark = FALSE, xaxis = list(), yaxis = list(), ...) {
  fg <- if (isTRUE(dark)) "#e6e6e6" else "#191919"
  grid <- if (isTRUE(dark)) "#3a3a3a" else "#e6e6e6"
  axis <- list(
    gridcolor = grid, zerolinecolor = grid, linecolor = grid,
    tickfont = list(color = fg), automargin = TRUE
  )
  p |>
    plotly::layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      font = list(color = fg, size = 13),
      xaxis = utils::modifyList(axis, xaxis),
      yaxis = utils::modifyList(axis, yaxis),
      legend = list(orientation = "h", x = 0, y = 1.12),
      margin = list(l = 60, r = 20, t = 40, b = 50),
      hoverlabel = list(font = list(size = 13)),
      ...
    ) |>
    plotly::config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d"))
}

#' Spinner wrapper with project defaults
#'
#' @param ui An output UI element.
#'
#' @return The element wrapped in a loading spinner.
#' @export
with_spinner <- function(ui) {
  shinycssloaders::withSpinner(ui, type = 8, color = credit_palette()$accent)
}
