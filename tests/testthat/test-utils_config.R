test_that("config holds seeds, paths and modeling settings", {
  cfg <- project_config()
  expect_true(all(c("data", "paths", "seeds", "modeling", "explain") %in% names(cfg)))
  expect_equal(project_config("modeling")$cost_ratio_fn_fp, 5)
  expect_error(project_config("nope"), "Unknown config entry")
  expect_type(project_seed("split"), "integer")
  expect_error(project_seed("nope"), "No seed configured")
  expect_error(project_path("nope"), "Unknown project folder")
})

test_that("CREDITRISK_ROOT moves every project path", {
  root <- withr::local_tempdir()
  withr::local_envvar(CREDITRISK_ROOT = root)
  expect_equal(project_root(), normalizePath(root))
  expect_equal(project_path("models", "x.rds"), file.path(normalizePath(root), "models", "x.rds"))
  # config still found (installed copy) when the root has no inst/ folder
  expect_true(file.exists(config_file()))
})

test_that("GOLEM_CONFIG_PATH overrides the config file", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("default:", "  seeds:", "    split: 7", "  paths:", "    data: elsewhere"), f)
  withr::local_envvar(GOLEM_CONFIG_PATH = f)
  expect_equal(config_file(), f)
  expect_equal(project_seed("split"), 7L)
  expect_match(project_path("data"), "elsewhere$")
})
