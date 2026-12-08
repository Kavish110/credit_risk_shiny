# Entry point for shinyapps.io and Posit Connect (Cloud), which look for an
# app.R at the project root. It loads the package from source and starts the
# app; nothing is trained here. See DEPLOYMENT.md.
pkgload::load_all(export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)
options("golem.app.prod" = TRUE)
creditriskshiny::run_app()
