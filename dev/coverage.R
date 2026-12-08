# Test coverage of the non-UI code, saved to coverage/.
#
# UI builders (functions that only assemble HTML) are excluded; module
# servers, fct_* and utils_* are all measured. Run from the project root:
#   Rscript dev/coverage.R
# covr::report() needs DT, which is not part of the project stack, so the
# report is written as Markdown plus a Cobertura XML file for CI tools.

Sys.setenv(NOT_CRAN = "true")
ui_functions <- c(
  "^mod_[a-z]+_ui$", "^app_ui$", "^app_theme$", "^golem_add_external_resources$",
  "^about_methodology$", "^about_limitations$"
)
cov <- covr::package_coverage(".", type = "tests", function_exclusions = ui_functions, quiet = TRUE)

dir.create("coverage", showWarnings = FALSE)
covr::to_cobertura(cov, filename = "coverage/cobertura.xml")

by_file <- covr::tally_coverage(cov, by = "line")
files <- split(by_file, by_file$filename)
summary <- data.frame(
  file = names(files),
  lines = vapply(files, nrow, integer(1)),
  covered = vapply(files, function(f) sum(f$value > 0), integer(1)),
  row.names = NULL
)
summary$percent <- round(100 * summary$covered / summary$lines, 1)
total <- covr::percent_coverage(cov)

zero <- covr::zero_coverage(cov)
lines_out <- c(
  "# Test coverage (non-UI code)",
  "",
  sprintf("Generated %s by `dev/coverage.R`.", format(Sys.time(), "%Y-%m-%d %H:%M %Z")),
  "",
  sprintf("**Overall: %.1f%%** of %d measured lines.", total, sum(summary$lines)),
  "",
  "Excluded UI builders: `mod_*_ui()`, `app_ui()`, `app_theme()`,",
  "`golem_add_external_resources()`, `about_methodology()`, `about_limitations()`.",
  "",
  "| File | Lines | Covered | % |",
  "|---|---:|---:|---:|",
  sprintf("| %s | %d | %d | %.1f |", summary$file, summary$lines, summary$covered, summary$percent),
  "",
  "## Uncovered lines",
  "",
  if (nrow(zero)) {
    c(
      "| File | Line | Function |", "|---|---:|---|",
      sprintf("| %s | %d | %s |", zero$filename, zero$line, zero$functions)
    )
  } else {
    "None."
  }
)
writeLines(lines_out, "coverage/coverage.md")
message(sprintf("Coverage: %.1f%%", total))
if (total < 80) stop("Coverage is below the 80% target.")
