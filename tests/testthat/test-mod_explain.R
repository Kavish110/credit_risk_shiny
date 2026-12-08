test_that("explain server draws importance and partial dependence", {
  app_data <- make_test_app_data()
  testServer(mod_explain_server, args = list(app_data = app_data), {
    expect_true(nzchar(output$importance$src))
    session$setInputs(feature = "limit_bal")
    expect_true(nzchar(output$pdp$src))
    session$setInputs(feature = "sex")
    expect_true(nzchar(output$pdp$src))
    session$setInputs(feature = "not_a_feature")
    expect_error(output$pdp, "No profile available")
  })
  expect_s3_class(mod_explain_ui("x"), "shiny.tag")
})
