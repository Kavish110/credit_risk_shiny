#' Confusion matrix as an HTML table
#'
#' @param m One row of [cost_curve()] output.
#'
#' @return An HTML table.
#' @noRd
confusion_table_html <- function(m) {
  n <- m$tp + m$fp + m$fn + m$tn
  cell <- function(count, label, cls) {
    tags$td(
      class = cls,
      tags$div(tags$strong(format(count, big.mark = ","))),
      tags$div(class = "small", sprintf("%s (%.1f%%)", label, 100 * count / n))
    )
  }
  tags$table(
    class = "table table-bordered confusion-table mb-0",
    tags$thead(tags$tr(
      tags$th(""), tags$th("Actually defaulted"), tags$th("Did not default")
    )),
    tags$tbody(
      tags$tr(
        tags$th("Flagged"),
        cell(m$tp, "caught", "cm-good"),
        cell(m$fp, "false alarm", "cm-bad")
      ),
      tags$tr(
        tags$th("Not flagged"),
        cell(m$fn, "missed", "cm-bad"),
        cell(m$tn, "correctly approved", "cm-good")
      )
    )
  )
}

#' Model performance tab UI
#'
#' @param id Module id.
#' @noRd
mod_performance_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      title = "Settings", width = 320,
      radioButtons(
        ns("data"), "Evaluate on",
        choices = c(
          "Cross validation (training data, out of fold)" = "oof",
          "Held-out test set" = "test"
        ),
        selected = "test"
      ),
      sliderInput(
        ns("cost_ratio"), "Cost of a missed defaulter vs a false alarm",
        min = 1, max = 20, value = 5, step = 0.5, post = "x"
      ),
      sliderInput(
        ns("threshold"), "Decision threshold",
        min = 0.01, max = 0.99, value = 0.2, step = 0.01
      ),
      actionButton(
        ns("use_recommended"), "Use recommended threshold",
        icon = icon("wand-magic-sparkles"), class = "btn-sm"
      ),
      p(
        class = "muted-note mt-3",
        "The recommended threshold minimises expected cost on the cross validation",
        "predictions. It never uses the test set, which is only used to report results."
      )
    ),
    bslib::layout_column_wrap(
      width = 1 / 4, fill = FALSE,
      bslib::value_box(
        title = "Recommended threshold", value = textOutput(ns("recommended")),
        showcase = bsicons::bs_icon("sliders"), theme = "primary",
        p(class = "small mb-0", "lowest expected cost (cross validation)")
      ),
      bslib::value_box(
        title = "Expected cost per client", value = textOutput(ns("cost")),
        showcase = bsicons::bs_icon("cash-coin"), theme = "warning",
        p(class = "small mb-0", textOutput(ns("cost_note"), inline = TRUE))
      ),
      bslib::value_box(
        title = "Defaulters caught (recall)", value = textOutput(ns("recall")),
        showcase = bsicons::bs_icon("bullseye"), theme = "success"
      ),
      bslib::value_box(
        title = "Flags that default (precision)", value = textOutput(ns("precision")),
        showcase = bsicons::bs_icon("flag"), theme = "secondary"
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6), fill = FALSE,
      bslib::card(
        full_screen = TRUE,
        bslib::card_header("ROC curve"),
        with_spinner(plotly::plotlyOutput(ns("roc"), height = "340px"))
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header("Precision-recall curve"),
        with_spinner(plotly::plotlyOutput(ns("pr"), height = "340px"))
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header("Calibration"),
        with_spinner(plotly::plotlyOutput(ns("calibration"), height = "340px")),
        bslib::card_footer(textOutput(ns("calibration_note"), inline = TRUE))
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header("Expected cost by threshold"),
        with_spinner(plotly::plotlyOutput(ns("cost_curve"), height = "340px")),
        bslib::card_footer(
          "Orange dashed line: recommended threshold. Grey dotted line: selected threshold."
        )
      )
    ),
    bslib::card(
      bslib::card_header(textOutput(ns("cm_title"), inline = TRUE)),
      uiOutput(ns("confusion")),
      bslib::card_footer(textOutput(ns("cm_note"), inline = TRUE))
    )
  )
}

#' Model performance tab server
#'
#' @param id Module id.
#' @param app_data Data from [load_app_data()].
#' @param dark Reactive, `TRUE` in dark mode.
#' @noRd
mod_performance_server <- function(id, app_data, dark = reactive(FALSE)) {
  moduleServer(id, function(input, output, session) {
    meta <- app_data$metadata
    oof <- app_data$oof_preds
    sets <- list(oof = oof, test = app_data$test_preds)
    set_names <- c(oof = "cross validation", test = "test set")

    # start from the pinned settings
    updateSliderInput(session, "cost_ratio", value = meta$cost_ratio)
    updateSliderInput(session, "threshold", value = meta$threshold)

    preds <- reactive({
      req(input$data %in% names(sets))
      sets[[input$data]]
    })

    cost_ratio <- reactive({
      req(is.numeric(input$cost_ratio), input$cost_ratio > 0)
      input$cost_ratio
    })

    # threshold choice uses the out of fold predictions only
    recommended <- reactive({
      choose_threshold(oof$default_next_month, oof$.pred_yes, cost_ratio())$threshold
    })

    observeEvent(cost_ratio(), ignoreInit = TRUE, {
      updateSliderInput(session, "threshold", value = recommended())
    })
    observeEvent(input$use_recommended, {
      updateSliderInput(session, "threshold", value = recommended())
    })

    curve <- reactive({
      cost_curve(preds()$default_next_month, preds()$.pred_yes, cost_ratio())
    })
    at_threshold <- reactive({
      req(input$threshold)
      cost_curve(
        preds()$default_next_month, preds()$.pred_yes, cost_ratio(),
        thresholds = input$threshold
      )
    })

    output$recommended <- renderText(sprintf("%.2f", recommended()))
    output$cost <- renderText(sprintf("%.3f", at_threshold()$cost))
    output$cost_note <- renderText({
      y <- preds()$default_next_month == "yes"
      sprintf(
        "flag nobody: %.3f, flag everyone: %.3f",
        cost_ratio() * mean(y), mean(!y)
      )
    })
    output$recall <- renderText(fmt_pct(at_threshold()$recall))
    output$precision <- renderText(fmt_pct(at_threshold()$precision))

    output$roc <- plotly::renderPlotly(friendly(
      plot_roc_plotly(performance_curves(preds()), dark = dark()),
      "The ROC curve could not be drawn."
    )) |> bindCache(input$data, dark())

    output$pr <- plotly::renderPlotly(friendly(
      plot_pr_plotly(performance_curves(preds()), dark = dark()),
      "The precision-recall curve could not be drawn."
    )) |> bindCache(input$data, dark())

    output$calibration <- plotly::renderPlotly(friendly(
      plot_calibration_plotly(calibration_bins(preds()), dark = dark()),
      "The calibration plot could not be drawn."
    )) |> bindCache(input$data, dark())

    output$calibration_note <- renderText(sprintf(
      paste(
        "Clients grouped into 10 equal bins by predicted probability;",
        "whiskers are 95%% intervals. Calibration method: %s."
      ),
      meta$calibration
    ))

    output$cost_curve <- plotly::renderPlotly(friendly(
      plot_cost_plotly(curve(), recommended(), input$threshold, dark = dark()),
      "The cost curve could not be drawn."
    ))

    output$cm_title <- renderText(sprintf(
      "Confusion matrix at threshold %.2f (%s, %s clients)",
      input$threshold, set_names[[input$data]], format(nrow(preds()), big.mark = ",")
    ))
    output$confusion <- renderUI(friendly(
      confusion_table_html(at_threshold()),
      "The confusion matrix could not be shown."
    ))
    output$cm_note <- renderText({
      m <- at_threshold()
      sprintf(
        "Expected cost = (%s x %s missed + %s false alarms) / %s clients = %.3f per client.",
        format(cost_ratio()), format(m$fn, big.mark = ","), format(m$fp, big.mark = ","),
        format(m$tp + m$fp + m$fn + m$tn, big.mark = ","), m$cost
      )
    })

    invisible(list(recommended = recommended, at_threshold = at_threshold))
  })
}
