#' Run the Shiny Application
#'
#' Loads the processed data, predictions, explanations and the pinned model
#' once, before the app starts, and shares them read-only with every session.
#'
#' @param app_data Preloaded data from [load_app_data()]. Loaded automatically
#'   when `NULL`; tests pass a ready-made object.
#' @param ... arguments to pass to golem_opts.
#' See `?golem::get_golem_options` for more details.
#' @inheritParams shiny::shinyApp
#'
#' @return A `shiny.appobj`. Printing it (or passing it to [shiny::runApp()])
#'   starts the app.
#' @export
#' @importFrom shiny shinyApp
#' @importFrom golem with_golem_options
run_app <- function(onStart = NULL,
                    options = list(),
                    enableBookmarking = NULL,
                    uiPattern = "/",
                    app_data = NULL,
                    ...) {
  if (is.null(app_data)) {
    app_data <- load_app_data()
  }
  thematic::thematic_shiny()
  with_golem_options(
    app = shinyApp(
      ui = app_ui,
      server = function(input, output, session) {
        app_server(input, output, session, app_data = app_data)
      },
      onStart = onStart,
      options = options,
      enableBookmarking = enableBookmarking,
      uiPattern = uiPattern
    ),
    golem_opts = list(...)
  )
}
