# Code style configuration for the project.
# styler has no config file of its own, so the style settings live here:
# tidyverse style, 2 space indent, applied to app code, pipeline, tests and report.
style_project <- function() {
  style <- styler::tidyverse_style(indent_by = 2L, strict = TRUE)
  for (dir in c("R", "pipeline", "tests", "dev")) {
    styler::style_dir(dir, transformers = style, exclude_dirs = "tests/testthat/_snaps")
  }
  styler::style_file("reports/eda.qmd", transformers = style)
}

# Lint rules are in .lintr at the project root.
lint_project <- function() {
  lints <- lintr::lint_dir(".")
  print(lints)
  invisible(lints)
}

if (sys.nframe() == 0L) {
  style_project()
  lints <- lint_project()
  if (length(lints) > 0L) quit(status = 1L)
}
