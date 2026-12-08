#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @param app_data Data loaded once at startup by [load_app_data()].
#' @import shiny
#' @noRd
app_server <- function(input, output, session, app_data) {
  dark <- reactive(identical(input$dark_mode, "dark"))
  mod_overview_server("overview", app_data)
  mod_explore_server("explore", app_data, dark)
  mod_performance_server("performance", app_data, dark)
  mod_predict_server("predict", app_data, dark)
  mod_explain_server("explain", app_data, dark)
}
