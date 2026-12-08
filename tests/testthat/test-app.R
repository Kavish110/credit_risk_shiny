test_that("app UI builds every tab and the server wires the modules", {
  ui <- app_ui(NULL)
  html <- as.character(ui)
  for (tab in c("Overview", "Explore", "Model performance", "Predict", "Explain", "About")) {
    expect_match(html, tab, fixed = TRUE)
  }
  expect_s3_class(app_theme(), "bs_theme")

  app_data <- make_test_app_data()
  testServer(
    function(input, output, session) app_server(input, output, session, app_data = app_data),
    {
      session$setInputs(dark_mode = "dark")
      expect_true(TRUE)
    }
  )
})

test_that("run_app returns an app object without loading artefacts when data is given", {
  withr::defer(thematic::thematic_off()) # run_app() switches thematic on globally
  app <- run_app(app_data = make_test_app_data())
  expect_s3_class(app, "shiny.appobj")
})

test_that("about tab lists methodology, limitations and the model card", {
  expect_length(about_methodology(), 8)
  expect_true(any(grepl("Taiwanese", about_limitations())))
  md <- withr::local_tempfile(fileext = ".md")
  writeLines(c("# Model card", "", "Some **text**."), md)
  card <- model_card_html(md)
  expect_match(as.character(card), "<h1")
  expect_match(as.character(model_card_html(tempfile())), "not available")
  expect_s3_class(mod_about_ui("x"), "bslib_fragment")
})

test_that("friendly turns errors into a user message and keeps validation errors", {
  expect_equal(friendly(1 + 1), 2)
  expect_warning(
    err <- tryCatch(friendly(stop("boom"), "Nice message"), error = function(e) e),
    "boom"
  )
  expect_s3_class(err, "shiny.silent.error")
  expect_match(conditionMessage(err), "Nice message")
  v <- tryCatch(
    friendly(shiny::validate(shiny::need(FALSE, "Pick something"))),
    error = function(e) e
  )
  expect_match(conditionMessage(v), "Pick something")
})

test_that("plotly_theme and spinner helpers work", {
  p <- plotly::plot_ly(x = 1:3, y = 1:3, type = "scatter", mode = "lines")
  themed <- plotly_theme(p, dark = TRUE, xaxis = list(title = "x"))
  built <- plotly::plotly_build(themed)
  expect_equal(built$x$layout$xaxis$title, "x")
  expect_equal(built$x$layout$font$color, "#e6e6e6")
  expect_s3_class(with_spinner(shiny::plotOutput("p")), c("shiny.tag", "shiny.tag.list"))
})

test_that("load_app_data reads artefacts from the project folders", {
  root <- withr::local_tempdir()
  withr::local_envvar(CREDITRISK_ROOT = root)
  app_data <- make_test_app_data()
  write_parquet_file(app_data$train, project_path("data", "train.parquet"))
  write_parquet_file(app_data$oof_preds, project_path("data", "oof_predictions.parquet"))
  write_parquet_file(app_data$test_preds, project_path("data", "test_predictions.parquet"))
  write_parquet_file(app_data$importance, project_path("data", "explain_importance.parquet"))
  write_parquet_file(app_data$pdp, project_path("data", "explain_pdp.parquet"))
  pin_final_model(app_data$bundle$model$model, NULL, app_data$metadata)

  loaded <- load_app_data(explainer_rows = 50)
  expect_named(loaded, c(
    "train", "oof_preds", "test_preds", "importance", "pdp",
    "bundle", "explainer", "metadata"
  ))
  expect_equal(nrow(loaded$explainer$data), 50)
  expect_equal(loaded$metadata$threshold, app_data$metadata$threshold)
})
