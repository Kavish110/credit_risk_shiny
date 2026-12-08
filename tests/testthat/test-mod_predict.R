template_inputs <- function() {
  ex <- as.list(scoring_template(1))
  ex$id <- NULL
  ex
}

test_that("form_to_client builds one row with all predictors", {
  client <- form_to_client(template_inputs())
  expect_equal(nrow(client), 1)
  expect_named(client, predictor_columns())
  partial <- template_inputs()
  partial$age <- NULL
  expect_true(is.na(form_to_client(partial)$age))
})

test_that("single client scoring returns probability, decision and explanation", {
  app_data <- make_test_app_data()
  testServer(mod_predict_server, args = list(app_data = app_data), {
    expect_match(as.character(output$result$html), "Score client")
    do.call(session$setInputs, template_inputs())
    session$setInputs(score = 1)
    res <- session$returned$client()
    expect_true(res$ok)
    s <- session$returned$scored()
    expected <- score_clients(app_data$bundle, scoring_template(1))
    expect_equal(s$.pred_yes, expected$.pred_yes)
    html <- as.character(output$result$html)
    expect_match(html, "Probability of default")
    expect_match(html, if (s$.pred_class == "yes") "Flag for review" else "Approve")
    expect_true(nzchar(output$explanation$src))
  })
})

test_that("invalid single client input is reported, not scored", {
  app_data <- make_test_app_data()
  testServer(mod_predict_server, args = list(app_data = app_data), {
    inputs <- template_inputs()
    inputs$age <- 10
    do.call(session$setInputs, inputs)
    session$setInputs(score = 1)
    expect_false(session$returned$client()$ok)
    expect_null(session$returned$scored())
    expect_match(as.character(output$result$html), "cannot be scored")
    expect_error(output$explanation, "Score a valid client")
  })
})

test_that("batch upload scores a good file and offers a download", {
  app_data <- make_test_app_data()
  testServer(mod_predict_server, args = list(app_data = app_data), {
    session$setInputs(upload = list(datapath = fixture_csv("batch_good.csv"), name = "good.csv"))
    b <- session$returned$batch()
    expect_true(b$ok)
    expect_equal(nrow(b$scored), 4)
    expect_match(as.character(output$batch_status$html), "4 clients scored")
    expect_true(nzchar(output$batch_table))
    expect_match(as.character(output$batch_download_ui$html), "Download scored clients")
    out <- utils::read.csv(output$download)
    expect_equal(nrow(out), 4)
    expect_true(all(c("id", "probability_default", "decision") %in% names(out)))
    tmpl <- utils::read.csv(output$template)
    expect_named(tmpl, names(scoring_template()))
  })
})

test_that("batch upload explains what is wrong with a malformed file", {
  app_data <- make_test_app_data()
  testServer(mod_predict_server, args = list(app_data = app_data), {
    bad <- fixture_csv("batch_malformed.csv")
    session$setInputs(upload = list(datapath = bad, name = "bad.csv"))
    b <- session$returned$batch()
    expect_false(b$ok)
    expect_match(as.character(output$batch_status$html), "Missing required column")
    expect_error(output$batch_table, "Upload a valid CSV")

    f <- withr::local_tempfile(fileext = ".csv")
    writeLines("not a csv", f)
    session$setInputs(upload = list(datapath = f, name = "x.csv"))
    expect_match(as.character(output$batch_status$html), "does not look like")
  })
  expect_s3_class(mod_predict_ui("x"), "bslib_fragment")
})
