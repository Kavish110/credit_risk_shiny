#' Bootstrap theme for the app
#'
#' @return A `bslib` theme.
#' @noRd
app_theme <- function() {
  pal <- credit_palette()
  bslib::bs_theme(
    version = 5,
    primary = pal$accent,
    secondary = "#6c757d",
    base_font = bslib::font_collection(
      "system-ui", "-apple-system", "Segoe UI", "Roboto", "Helvetica Neue", "Arial", "sans-serif"
    ),
    "navbar-brand-font-size" = "1.15rem"
  )
}

#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @noRd
app_ui <- function(request) {
  tagList(
    golem_add_external_resources(),
    bslib::page_navbar(
      title = tags$span(bsicons::bs_icon("credit-card-2-front"), "Credit default risk"),
      window_title = "Credit default risk",
      id = "main_nav",
      theme = app_theme(),
      fillable = FALSE,
      bslib::nav_panel("Overview", mod_overview_ui("overview"), icon = bsicons::bs_icon("house")),
      bslib::nav_panel("Explore", mod_explore_ui("explore"), icon = bsicons::bs_icon("search")),
      bslib::nav_panel(
        "Model performance", mod_performance_ui("performance"),
        icon = bsicons::bs_icon("graph-up")
      ),
      bslib::nav_panel(
        "Predict", mod_predict_ui("predict"),
        icon = bsicons::bs_icon("person-check")
      ),
      bslib::nav_panel("Explain", mod_explain_ui("explain"), icon = bsicons::bs_icon("lightbulb")),
      bslib::nav_panel("About", mod_about_ui("about"), icon = bsicons::bs_icon("info-circle")),
      bslib::nav_spacer(),
      bslib::nav_item(bslib::input_dark_mode(id = "dark_mode", mode = "light"))
    )
  )
}

#' Add external Resources to the Application
#'
#' This function is internally used to add external
#' resources inside the Shiny application.
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function() {
  add_resource_path(
    "www",
    app_sys("app/www")
  )
  reports <- project_path("reports")
  if (dir.exists(reports)) {
    add_resource_path("reports", reports)
  }

  tags$head(
    favicon(),
    # stylesheet linked directly: golem::bundle_resources() would add a
    # second <title> next to the one page_navbar() writes
    tags$link(rel = "stylesheet", type = "text/css", href = "www/custom.css")
  )
}
