# End-to-end tests drive the real app with the pipeline's artefacts
# (data/ and models/ must exist: run targets::tar_make() first).
# Run with: Sys.setenv(NOT_CRAN = "true"); testthat::test_dir("tests/shinytest2/testthat")
pkgload::load_all(testthat::test_path("..", "..", ".."), quiet = TRUE, export_all = FALSE)


start_app <- function(name) {
  shinytest2::AppDriver$new(
    function() {
      library(creditriskshiny)
      run_app()
    },
    name = name, height = 900, width = 1400,
    load_timeout = 60000, timeout = 30000
  )
}

fixture <- function(file) {
  normalizePath(testthat::test_path("..", "fixtures", file))
}
