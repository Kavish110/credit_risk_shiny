# Segment variables offered in the Explore tab.
explore_segments <- function() {
  c(
    "Latest repayment status" = "pay_1",
    "Months with a payment delay" = "months_delayed",
    "Credit limit quintile" = "limit_quintile",
    "Age band" = "age_band",
    "Sex" = "sex",
    "Education" = "education",
    "Marital status" = "marriage"
  )
}

#' Add the derived segment columns used in the Explore tab
#'
#' @param df Cleaned data.
#'
#' @return `df` with `age_band`, `limit_quintile` and `months_delayed`.
#' @noRd
add_explore_columns <- function(df) {
  df$age_band <- age_band(df$age)
  breaks <- unique(stats::quantile(df$limit_bal, probs = seq(0, 1, 0.2)))
  df$limit_quintile <- cut(
    df$limit_bal, breaks,
    include.lowest = TRUE, dig.lab = 7,
    labels = paste0("Q", seq_len(length(breaks) - 1))
  )
  status <- as.matrix(df[paste0("pay_", 1:6)])
  df$months_delayed <- factor(rowSums(status >= 1), levels = 0:6)
  df
}

#' Apply the Explore tab filters
#'
#' @param df Data with the explore columns.
#' @param sex,education,marriage Allowed values (all if `NULL`).
#' @param age,limit Numeric ranges.
#' @param pay_1 Allowed latest repayment statuses (all if `NULL`).
#'
#' @return The filtered data.
#' @noRd
filter_clients <- function(df, sex = NULL, education = NULL, marriage = NULL,
                           age = NULL, limit = NULL, pay_1 = NULL) {
  keep <- rep(TRUE, nrow(df))
  if (!is.null(sex)) keep <- keep & df$sex %in% sex
  if (!is.null(education)) keep <- keep & df$education %in% education
  if (!is.null(marriage)) keep <- keep & df$marriage %in% marriage
  if (!is.null(age)) keep <- keep & df$age >= age[1] & df$age <= age[2]
  if (!is.null(limit)) keep <- keep & df$limit_bal >= limit[1] & df$limit_bal <= limit[2]
  if (!is.null(pay_1)) keep <- keep & df$pay_1 %in% as.integer(pay_1)
  df[keep, , drop = FALSE]
}

money_col <- function(name) {
  reactable::colDef(name = name, format = reactable::colFormat(separators = TRUE))
}

status_choices <- function() {
  c(
    "No balance (-2)" = -2, "Paid in full (-1)" = -1, "Minimum paid (0)" = 0,
    "1 month late" = 1, "2 months late" = 2, "3+ months late" = 3,
    "4 months late" = 4, "5 months late" = 5, "6 months late" = 6,
    "7 months late" = 7, "8 months late" = 8
  )
}

#' Explore tab UI
#'
#' @param id Module id.
#' @noRd
mod_explore_ui <- function(id) {
  ns <- NS(id)
  lv <- category_levels()
  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      title = "Filters", width = 300,
      checkboxGroupInput(ns("sex"), "Sex", choices = lv$sex, selected = lv$sex, inline = TRUE),
      checkboxGroupInput(
        ns("education"), "Education",
        choices = lv$education, selected = lv$education
      ),
      checkboxGroupInput(
        ns("marriage"), "Marital status",
        choices = lv$marriage, selected = lv$marriage, inline = TRUE
      ),
      sliderInput(ns("age"), "Age", min = 18, max = 80, value = c(18, 80)),
      sliderInput(
        ns("limit"), "Credit limit (NT$)",
        min = 0, max = 1000000, value = c(0, 1000000), step = 10000, sep = ","
      ),
      selectizeInput(
        ns("pay_1"), "Latest repayment status",
        choices = status_choices(), multiple = TRUE,
        options = list(placeholder = "All statuses")
      ),
      actionButton(ns("reset"), "Reset filters", icon = icon("rotate-left"), class = "btn-sm")
    ),
    bslib::layout_column_wrap(
      width = 1 / 3, fill = FALSE,
      bslib::value_box(
        title = "Clients selected", value = textOutput(ns("n_selected")),
        showcase = bsicons::bs_icon("funnel"), theme = "secondary"
      ),
      bslib::value_box(
        title = "Default rate", value = textOutput(ns("rate_selected")),
        showcase = bsicons::bs_icon("percent"), theme = "warning"
      ),
      bslib::value_box(
        title = "Median credit limit", value = textOutput(ns("limit_selected")),
        showcase = bsicons::bs_icon("cash-stack"), theme = "primary"
      )
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header(
        class = "d-flex justify-content-between align-items-center",
        "Default rate by segment",
        tags$div(
          style = "min-width: 260px;",
          selectInput(ns("segment"), NULL, choices = explore_segments(), width = "100%")
        )
      ),
      with_spinner(plotly::plotlyOutput(ns("segment_plot"), height = "380px")),
      bslib::card_footer(
        "Bars: default rate in each segment of the selected clients. Hover for counts.",
        "Dashed line: default rate of the selected clients."
      )
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header("Clients (training data)"),
      with_spinner(reactable::reactableOutput(ns("table"))),
      bslib::card_footer(textOutput(ns("table_note"), inline = TRUE))
    )
  )
}

#' Explore tab server
#'
#' @param id Module id.
#' @param app_data Data from [load_app_data()].
#' @param dark Reactive, `TRUE` in dark mode.
#' @param max_table_rows Rows sent to the browser for the table.
#' @noRd
mod_explore_server <- function(id, app_data, dark = reactive(FALSE), max_table_rows = 2000) {
  moduleServer(id, function(input, output, session) {
    clients <- add_explore_columns(app_data$train)
    lv <- category_levels()

    observeEvent(input$reset, {
      updateCheckboxGroupInput(session, "sex", selected = lv$sex)
      updateCheckboxGroupInput(session, "education", selected = lv$education)
      updateCheckboxGroupInput(session, "marriage", selected = lv$marriage)
      updateSliderInput(session, "age", value = c(18, 80))
      updateSliderInput(session, "limit", value = c(0, 1000000))
      updateSelectizeInput(session, "pay_1", selected = character())
    })

    filtered <- reactive({
      filter_clients(
        clients,
        sex = input$sex, education = input$education, marriage = input$marriage,
        age = input$age, limit = input$limit,
        pay_1 = if (length(input$pay_1)) input$pay_1 else NULL
      )
    })

    output$n_selected <- renderText(format(nrow(filtered()), big.mark = ","))
    output$rate_selected <- renderText({
      if (nrow(filtered()) == 0) "-" else fmt_pct(mean(filtered()$default_next_month))
    })
    output$limit_selected <- renderText({
      if (nrow(filtered()) == 0) {
        return("-")
      }
      paste0("NT$ ", format(stats::median(filtered()$limit_bal), big.mark = ","))
    })

    output$segment_plot <- plotly::renderPlotly(friendly(
      {
        df <- filtered()
        validate(need(nrow(df) > 0, "No clients match these filters. Try widening them."))
        seg <- req(input$segment)
        rates <- default_rate_by(df, seg)
        rates <- rates[order(rates$segment), ]
        label <- names(explore_segments())[explore_segments() == seg]
        plot_segment_plotly(rates, label, overall = mean(df$default_next_month), dark = dark())
      },
      "The segment chart could not be drawn."
    )) |>
      bindCache(
        input$sex, input$education, input$marriage, input$age, input$limit,
        input$pay_1, input$segment, dark()
      )

    output$table <- reactable::renderReactable(friendly(
      {
        df <- filtered()
        validate(need(nrow(df) > 0, "No clients match these filters."))
        show <- utils::head(df, max_table_rows)
        show <- show[c(
          "id", "default_next_month", "limit_bal", "sex", "education", "marriage", "age",
          paste0("pay_", 1:6), "bill_amt1", "pay_amt1"
        )]
        reactable::reactable(
          show,
          searchable = TRUE, filterable = FALSE, sortable = TRUE, compact = TRUE,
          striped = TRUE, defaultPageSize = 10, highlight = TRUE,
          columns = list(
            default_next_month = reactable::colDef(
              name = "Defaulted",
              cell = function(v) ifelse(v == 1, "yes", "no")
            ),
            education = reactable::colDef(minWidth = 140),
            limit_bal = money_col("Credit limit"),
            bill_amt1 = money_col("Bill (Sep)"),
            pay_amt1 = money_col("Paid (Sep)")
          )
        )
      },
      "The client table could not be shown."
    ))

    output$table_note <- renderText({
      n <- nrow(filtered())
      if (n > max_table_rows) {
        sprintf(
          "Showing the first %s of %s matching clients. Narrow the filters to see others.",
          format(max_table_rows, big.mark = ","), format(n, big.mark = ",")
        )
      } else {
        sprintf(
          "%s matching clients. Use the search box to find a client or value.",
          format(n, big.mark = ",")
        )
      }
    })

    invisible(filtered)
  })
}
