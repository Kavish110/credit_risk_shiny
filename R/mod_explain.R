#' Explain tab UI
#'
#' @param id Module id.
#' @noRd
mod_explain_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_columns(
    col_widths = c(6, 6), fill = FALSE,
    bslib::card(
      full_screen = TRUE,
      bslib::card_header("Which attributes matter most? (permutation importance)"),
      with_spinner(plotOutput(ns("importance"), height = "520px")),
      bslib::card_footer(
        "Each attribute is shuffled in turn and the drop in ROC AUC is measured.",
        "A bigger drop means the model relies on it more. Computed on 3,000",
        "training clients by the pipeline."
      )
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header(
        class = "d-flex justify-content-between align-items-center",
        "How does the predicted risk change with an attribute?",
        tags$div(
          style = "min-width: 240px;",
          selectInput(ns("feature"), NULL, choices = NULL, width = "100%")
        )
      ),
      with_spinner(plotOutput(ns("pdp"), height = "460px")),
      bslib::card_footer(
        "Partial dependence: the average predicted probability of default when every",
        "client is given the value on the x axis and everything else stays the same.",
        "Attributes are listed from most to least important."
      )
    )
  )
}

#' Explain tab server
#'
#' @param id Module id.
#' @param app_data Data from [load_app_data()].
#' @param dark Reactive, `TRUE` in dark mode.
#' @noRd
mod_explain_server <- function(id, app_data, dark = reactive(FALSE)) {
  moduleServer(id, function(input, output, session) {
    imp <- app_data$importance
    ordered <- imp$variable[order(-imp$mean_loss)]
    choices <- stats::setNames(ordered, feature_label(ordered))
    choices <- choices[choices %in% unique(app_data$pdp$variable)]
    updateSelectInput(session, "feature", choices = choices, selected = choices[[1]])

    output$importance <- renderPlot(friendly(
      plot_variable_importance(imp, top_n = 15) + theme_mode(dark()),
      "The importance chart could not be drawn."
    ), res = 96, bg = "transparent") |> bindCache("importance", dark())

    output$pdp <- renderPlot(friendly(
      {
        req(input$feature)
        validate(need(
          input$feature %in% app_data$pdp$variable,
          "No profile available for this attribute."
        ))
        plot_partial_dependence(app_data$pdp, input$feature) + theme_mode(dark())
      },
      "The partial dependence plot could not be drawn."
    ), res = 96, bg = "transparent") |>
      bindCache(input$feature, dark())
  })
}
