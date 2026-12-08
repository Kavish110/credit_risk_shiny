# Screenshots of each app tab for the README, saved to screenshots/.
# Needs the pipeline artefacts (run targets::tar_make() first) and Chrome.
# Run from the project root: NOT_CRAN=true Rscript dev/screenshots.R

pkgload::load_all(".", quiet = TRUE)
out <- file.path(project_root(), "screenshots")
dir.create(out, showWarnings = FALSE)

app <- shinytest2::AppDriver$new(
  function() {
    library(creditriskshiny)
    run_app()
  },
  name = "screenshots", width = 1400, height = 1000,
  load_timeout = 60000, timeout = 30000, seed = 1
)
on.exit(app$stop(), add = TRUE)
app$wait_for_idle(2000)

shoot <- function(name) {
  path <- file.path(out, paste0(name, ".png"))
  unlink(path) # AppDriver will not overwrite an existing file
  app$get_screenshot(path)
}

app$set_inputs(main_nav = "Overview", wait_ = FALSE)
app$wait_for_idle(2000)
shoot("01_overview")

app$set_inputs(main_nav = "Explore")
app$set_inputs(`explore-segment` = "pay_1")
app$wait_for_idle(2000)
shoot("02_explore")

app$set_inputs(main_nav = "Model performance")
app$wait_for_idle(3000)
shoot("03_model_performance")

app$set_inputs(main_nav = "Predict")
app$click("predict-score")
app$wait_for_idle(4000)
shoot("04_predict")

app$set_inputs(main_nav = "Explain")
app$wait_for_idle(3000)
shoot("05_explain")

app$set_inputs(main_nav = "About", wait_ = FALSE)
app$wait_for_idle(2000)
shoot("06_about")

logs <- as.data.frame(app$get_logs())
errors <- logs[logs$location == "chromote" & logs$level == "error", ]
if (nrow(errors)) print(errors)
message("Saved screenshots to ", out)
