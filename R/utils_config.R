#' Locate the project configuration file
#'
#' Uses `GOLEM_CONFIG_PATH` if set, then the source tree copy
#' (`inst/golem-config.yml` under the project root), then the installed copy.
#' The source tree is preferred so the targets pipeline works without the
#' package being installed.
#'
#' @return Path to the YAML config file.
#' @noRd
config_file <- function() {
  env_file <- Sys.getenv("GOLEM_CONFIG_PATH", "")
  if (nzchar(env_file)) {
    return(env_file)
  }
  src_file <- file.path(project_root(), "inst", "golem-config.yml")
  if (file.exists(src_file)) {
    return(src_file)
  }
  app_sys("golem-config.yml")
}

#' Project root directory
#'
#' `CREDITRISK_ROOT` overrides the default of `here::here()`. The Docker image
#' sets it so the app finds `data/` and `models/` regardless of where R starts.
#'
#' @return Absolute path to the project root.
#' @export
project_root <- function() {
  root <- Sys.getenv("CREDITRISK_ROOT", "")
  if (nzchar(root)) {
    return(normalizePath(root, mustWork = FALSE))
  }
  here::here()
}

#' Read project configuration
#'
#' @param value Optional name of a top level config entry (for example
#'   `"seeds"` or `"modeling"`). `NULL` returns the whole list.
#' @param config Config section to read, defaults to the active golem config.
#'
#' @return A list (or a single value when `value` is given).
#' @export
#' @examples
#' \dontrun{
#' project_config("seeds")$split
#' }
project_config <- function(value = NULL,
                           config = Sys.getenv(
                             "GOLEM_CONFIG_ACTIVE",
                             Sys.getenv("R_CONFIG_ACTIVE", "default")
                           )) {
  cfg <- config::get(value = NULL, config = config, file = config_file(), use_parent = FALSE)
  if (is.null(value)) {
    return(cfg)
  }
  if (!value %in% names(cfg)) {
    rlang::abort(paste0("Unknown config entry: '", value, "'."))
  }
  cfg[[value]]
}

#' Build a path inside one of the configured project folders
#'
#' @param folder One of the names under `paths` in the config
#'   (`"data_raw"`, `"data"`, `"models"`, `"reports"`).
#' @param ... Further path components.
#'
#' @return An absolute file path (not checked for existence).
#' @export
project_path <- function(folder, ...) {
  paths <- project_config("paths")
  if (!folder %in% names(paths)) {
    rlang::abort(paste0("Unknown project folder: '", folder, "'."))
  }
  file.path(project_root(), paths[[folder]], ...)
}

#' Look up a configured random seed
#'
#' @param step Name of the step, as listed under `seeds` in the config.
#'
#' @return An integer seed.
#' @export
project_seed <- function(step) {
  seeds <- project_config("seeds")
  if (!step %in% names(seeds)) {
    rlang::abort(paste0("No seed configured for step '", step, "'."))
  }
  as.integer(seeds[[step]])
}
