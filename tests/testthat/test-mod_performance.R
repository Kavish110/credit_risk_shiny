test_that("performance server recommends a threshold from out of fold predictions", {
  app_data <- make_test_app_data()
  oof <- app_data$oof_preds
  testServer(mod_performance_server, args = list(app_data = app_data), {
    session$setInputs(data = "test", cost_ratio = 5, threshold = 0.25)
    rec5 <- session$returned$recommended()
    expect_equal(rec5, choose_threshold(oof$default_next_month, oof$.pred_yes, 5)$threshold)
    expect_equal(output$recommended, sprintf("%.2f", rec5))

    at <- session$returned$at_threshold()
    expect_equal(
      at$cost,
      cost_curve(
        app_data$test_preds$default_next_month, app_data$test_preds$.pred_yes, 5, 0.25
      )$cost
    )
    expect_equal(output$cost, sprintf("%.3f", at$cost))
    expect_match(output$cost_note, "flag nobody")
    expect_match(output$cm_title, "test set, 200 clients")
    expect_match(output$cm_note, "Expected cost")
    for (o in c("roc", "pr", "calibration", "cost_curve")) expect_true(nzchar(output[[o]]))
    expect_match(output$confusion$html, "false alarm")

    # costlier misses -> lower (or equal) threshold, never computed on test data
    session$setInputs(cost_ratio = 15)
    expect_lte(session$returned$recommended(), rec5)

    session$setInputs(data = "oof")
    expect_match(output$cm_title, "cross validation, 400 clients")
    session$setInputs(use_recommended = 1)
  })
})

test_that("confusion_table_html shows all four cells", {
  m <- cost_curve(c(1, 0, 1, 0), c(0.9, 0.8, 0.1, 0.2), 5, 0.5)
  html <- as.character(confusion_table_html(m))
  for (txt in c("caught", "false alarm", "missed", "correctly approved")) expect_match(html, txt)
  expect_s3_class(mod_performance_ui("x"), "shiny.tag")
})
