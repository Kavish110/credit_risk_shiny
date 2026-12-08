month_names <- function() c("Sep", "Aug", "Jul", "Jun", "May", "Apr")

#' Collect the single client form into a one row data frame
#'
#' @param input Shiny input (or a named list with the same fields).
#'
#' @return A one row tibble with the 23 predictors.
#' @noRd
form_to_client <- function(input) {
  vals <- lapply(predictor_columns(), function(col) {
    v <- input[[col]]
    if (is.null(v) || length(v) == 0) NA else v
  })
  names(vals) <- predictor_columns()
  tibble::as_tibble(vals)
}

#' Predict tab UI
#'
#' @param id Module id.
#' @noRd
mod_predict_ui <- function(id) {
  ns <- NS(id)
  ex <- scoring_template(1)
  lv <- category_levels()
  months <- month_names()
  status_inputs <- lapply(1:6, function(i) {
    selectInput(
      ns(paste0("pay_", i)), months[i],
      choices = status_choices(), selected = ex[[paste0("pay_", i)]]
    )
  })
  money_inputs <- function(prefix, label_prefix) {
    lapply(1:6, function(i) {
      numericInput(
        ns(paste0(prefix, i)), paste(label_prefix, months[i]),
        value = ex[[paste0(prefix, i)]], step = 100
      )
    })
  }

  bslib::navset_card_underline(
    title = NULL,
    bslib::nav_panel(
      "Single client",
      bslib::layout_columns(
        col_widths = c(5, 7),
        tagList(
          bslib::accordion(
            open = c("Profile", "Repayment status"),
            bslib::accordion_panel(
              "Profile",
              icon = bsicons::bs_icon("person"),
              bslib::layout_column_wrap(
                width = 1 / 2,
                numericInput(
                  ns("limit_bal"), "Credit limit (NT$)",
                  value = ex$limit_bal, min = 1, step = 1000
                ),
                numericInput(ns("age"), "Age", value = ex$age, min = 18, max = 100, step = 1),
                selectInput(ns("sex"), "Sex", choices = lv$sex, selected = ex$sex),
                selectInput(
                  ns("education"), "Education",
                  choices = lv$education, selected = ex$education
                ),
                selectInput(
                  ns("marriage"), "Marital status",
                  choices = lv$marriage, selected = ex$marriage
                )
              )
            ),
            bslib::accordion_panel(
              "Repayment status",
              icon = bsicons::bs_icon("calendar-check"),
              bslib::layout_column_wrap(width = 1 / 3, !!!status_inputs)
            ),
            bslib::accordion_panel(
              "Bill amounts (NT$)",
              icon = bsicons::bs_icon("receipt"),
              bslib::layout_column_wrap(width = 1 / 3, !!!money_inputs("bill_amt", "Bill"))
            ),
            bslib::accordion_panel(
              "Payments (NT$)",
              icon = bsicons::bs_icon("wallet2"),
              bslib::layout_column_wrap(width = 1 / 3, !!!money_inputs("pay_amt", "Paid"))
            )
          ),
          div(
            class = "mt-3",
            actionButton(
              ns("score"), "Score client",
              icon = icon("calculator"), class = "btn-primary"
            )
          )
        ),
        tagList(
          uiOutput(ns("result")),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Why this score? Contribution of each attribute"),
            with_spinner(plotOutput(ns("explanation"), height = "420px")),
            bslib::card_footer(
              "Break-down explanation (DALEX): how each attribute moves this client's predicted",
              "probability away from the average client's. Orange raises the risk, blue lowers it."
            )
          )
        )
      )
    ),
    bslib::nav_panel(
      "Batch scoring (CSV)",
      bslib::layout_columns(
        col_widths = c(4, 8),
        tagList(
          fileInput(ns("upload"), "Upload a CSV of clients", accept = c(".csv", "text/csv")),
          p(
            class = "muted-note",
            "One row per client with the 23 attributes. Column names can be the ones",
            "in the template or the original UCI names (PAY_0, BILL_AMT1, ...); sex,",
            "education and marriage can be labels or the original numeric codes.",
            "Up to 50,000 rows."
          ),
          downloadButton(
            ns("template"), "Download template",
            class = "btn-sm btn-outline-secondary"
          ),
          hr(),
          uiOutput(ns("batch_status")),
          uiOutput(ns("batch_download_ui"))
        ),
        bslib::card(
          full_screen = TRUE,
          bslib::card_header("Scored clients"),
          with_spinner(reactable::reactableOutput(ns("batch_table")))
        )
      )
    )
  )
}

#' Predict tab server
#'
#' @param id Module id.
#' @param app_data Data from [load_app_data()].
#' @param dark Reactive, `TRUE` in dark mode.
#' @noRd
mod_predict_server <- function(id, app_data, dark = reactive(FALSE)) {
  moduleServer(id, function(input, output, session) {
    bundle <- app_data$bundle
    threshold <- bundle$metadata$threshold
    base_rate <- mean(app_data$train$default_next_month)

    # ---- single client --------------------------------------------------------
    iv <- shinyvalidate::InputValidator$new()
    iv$add_rule("limit_bal", shinyvalidate::sv_required())
    iv$add_rule("limit_bal", shinyvalidate::sv_gt(0, message_fmt = "Must be positive."))
    iv$add_rule("limit_bal", shinyvalidate::sv_lte(1e7, message_fmt = "Looks too large."))
    iv$add_rule("age", shinyvalidate::sv_required())
    iv$add_rule("age", shinyvalidate::sv_integer())
    iv$add_rule("age", shinyvalidate::sv_between(18, 100, message_fmt = "Must be 18 to 100."))
    for (col in c(paste0("bill_amt", 1:6), paste0("pay_amt", 1:6))) {
      iv$add_rule(col, shinyvalidate::sv_required())
    }
    for (col in paste0("pay_amt", 1:6)) {
      iv$add_rule(col, shinyvalidate::sv_gte(0, message_fmt = "Payments cannot be negative."))
    }

    client <- eventReactive(input$score, {
      iv$enable()
      if (!iv$is_valid()) {
        return(list(ok = FALSE, errors = "Please fix the highlighted fields."))
      }
      check_scoring_data(form_to_client(input))
    })

    scored <- reactive({
      res <- client()
      if (!isTRUE(res$ok)) {
        return(NULL)
      }
      score_clients(bundle, res$data, threshold = threshold)
    })

    output$result <- renderUI({
      if (is.null(input$score) || input$score == 0) {
        return(bslib::card(
          bslib::card_body(
            p(
              "Fill in the client's details (an example client is pre-filled) and press",
              strong("Score client"), "."
            )
          )
        ))
      }
      res <- client()
      if (!isTRUE(res$ok)) {
        return(div(
          class = "alert alert-danger", role = "alert",
          strong("This client cannot be scored yet."),
          tags$ul(class = "error-list", lapply(res$errors, tags$li))
        ))
      }
      s <- scored()
      flagged <- s$.pred_class == "yes"
      bslib::layout_column_wrap(
        width = 1 / 2, fill = FALSE,
        bslib::value_box(
          title = "Probability of default next month",
          value = fmt_pct(s$.pred_yes),
          showcase = bsicons::bs_icon("speedometer2"),
          theme = if (flagged) "warning" else "success",
          p(class = "small mb-0", sprintf("Average client: %s", fmt_pct(base_rate)))
        ),
        bslib::value_box(
          title = "Decision",
          value = if (flagged) "Flag for review" else "Approve",
          showcase = bsicons::bs_icon(if (flagged) "flag-fill" else "check-circle-fill"),
          theme = if (flagged) "danger" else "primary",
          p(
            class = "small mb-0",
            sprintf("Threshold %.2f (cost ratio %s)", threshold, format(bundle$metadata$cost_ratio))
          )
        )
      )
    })

    output$explanation <- renderPlot(friendly(
      {
        res <- client()
        validate(need(isTRUE(res$ok), "Score a valid client to see the explanation."))
        plot_client_explanation(explain_client(app_data$explainer, res$data)) + theme_mode(dark())
      },
      "The explanation could not be computed for this client."
    ), res = 96, bg = "transparent") |>
      bindCache(client(), dark())

    # ---- batch scoring --------------------------------------------------------
    output$template <- downloadHandler(
      filename = function() "credit_clients_template.csv",
      content = function(file) utils::write.csv(scoring_template(), file, row.names = FALSE)
    )

    batch <- reactive({
      req(input$upload)
      up <- read_upload(input$upload$datapath)
      if (!is.null(up$error)) {
        return(list(ok = FALSE, errors = up$error))
      }
      checked <- check_scoring_data(up$data)
      if (!checked$ok) {
        return(checked)
      }
      out <- tryCatch(
        list(ok = TRUE, scored = score_batch(bundle, checked$data, threshold = threshold)),
        error = function(e) {
          warning("[creditriskshiny] batch scoring failed: ", conditionMessage(e), call. = FALSE)
          list(
            ok = FALSE,
            errors = "The file passed the checks but could not be scored. Please contact support."
          )
        }
      )
      out
    })

    output$batch_status <- renderUI({
      b <- batch()
      if (!isTRUE(b$ok)) {
        return(div(
          class = "alert alert-danger", role = "alert",
          strong("The file could not be scored:"),
          tags$ul(class = "error-list", lapply(b$errors, tags$li))
        ))
      }
      s <- b$scored
      div(
        class = "alert alert-success", role = "status",
        strong(sprintf("%s clients scored.", format(nrow(s), big.mark = ","))),
        sprintf(
          " %s flagged for review (%s).",
          format(sum(s$decision == "flag for review"), big.mark = ","),
          fmt_pct(mean(s$decision == "flag for review"))
        )
      )
    })

    output$batch_download_ui <- renderUI({
      req(isTRUE(batch()$ok))
      downloadButton(session$ns("download"), "Download scored clients", class = "btn-primary")
    })

    output$download <- downloadHandler(
      filename = function() paste0("scored_clients_", format(Sys.Date(), "%Y%m%d"), ".csv"),
      content = function(file) {
        b <- batch()
        req(isTRUE(b$ok))
        utils::write.csv(b$scored, file, row.names = FALSE)
      }
    )

    output$batch_table <- reactable::renderReactable(friendly(
      {
        b <- batch()
        validate(need(isTRUE(b$ok), "Upload a valid CSV file to see scores here."))
        reactable::reactable(
          b$scored[c("id", "probability_default", "decision", "limit_bal", "age", "pay_1")],
          searchable = TRUE, compact = TRUE, striped = TRUE, defaultPageSize = 15,
          defaultSorted = list(probability_default = "desc"),
          columns = list(
            probability_default = reactable::colDef(
              name = "Probability of default",
              format = reactable::colFormat(percent = TRUE, digits = 1)
            ),
            limit_bal = money_col("Credit limit"),
            pay_1 = reactable::colDef(name = "Latest status")
          )
        )
      },
      "The scored clients could not be shown."
    ))

    invisible(list(client = client, scored = scored, batch = batch))
  })
}
