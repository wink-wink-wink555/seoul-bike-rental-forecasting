project_packages <- c("forecast", "ggplot2", "urca", "ranger", "jsonlite", "scales")

load_project <- function(root, envir = parent.frame()) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  if (!file.exists(file.path(root, "DESCRIPTION"))) {
    stop("Not a forecasting project directory: ", root, call. = FALSE)
  }
  local_library <- file.path(root, ".Rlib")
  if (!nzchar(Sys.getenv("RENV_PROJECT")) && dir.exists(local_library)) {
    .libPaths(c(local_library, .libPaths()))
  }
  missing <- project_packages[!vapply(project_packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Missing R packages: ", paste(missing, collapse = ", "),
         ". Run scripts/bootstrap.R first.", call. = FALSE)
  }
  if (.Platform$OS.type == "windows") {
    suppressWarnings(Sys.setlocale("LC_CTYPE", ".UTF-8"))
  }
  Sys.setlocale("LC_TIME", "C")
  Sys.setlocale("LC_COLLATE", "C")
  Sys.setenv(LANGUAGE = "en")
  options(stringsAsFactors = FALSE, scipen = 7, warn = 1)
  modules <- list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE)
  for (file in modules[basename(modules) != "runtime.R"]) {
    sys.source(file, envir = envir, keep.source = FALSE)
  }
  invisible(root)
}

package_versions <- function() {
  data.frame(package = project_packages,
             version = vapply(project_packages, function(p) {
               as.character(utils::packageVersion(p))
             }, character(1)), row.names = NULL)
}

runtime_dependency_versions <- function() {
  installed <- utils::installed.packages()
  dependencies <- tools::package_dependencies(project_packages, db = installed,
                                               which = c("Depends", "Imports", "LinkingTo"),
                                               recursive = TRUE)
  packages <- sort(intersect(unique(c(project_packages, unlist(dependencies))), rownames(installed)))
  stats::setNames(vapply(packages, function(p) {
    as.character(utils::packageVersion(p))
  }, character(1)), packages)
}

utc_now <- function() {
  format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

fingerprint <- function(value) {
  file <- tempfile()
  on.exit(unlink(file), add = TRUE)
  saveRDS(value, file, version = 2, compress = FALSE)
  unname(tools::md5sum(file))
}

code_fingerprint <- function(root, files = list.files(file.path(root, "R"), pattern = "\\.R$")) {
  files <- sort(files)
  paths <- file.path(root, "R", files)
  if (!all(file.exists(paths))) stop("Source file missing while computing fingerprint")
  fingerprint(stats::setNames(unname(tools::md5sum(paths)), files))
}

path_from_root <- function(root, path) {
  if (!grepl("^([A-Za-z]:|[/\\\\])", path)) path <- file.path(root, path)
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

parse_cli <- function(args, defaults = list(), flags = character()) {
  result <- defaults
  for (arg in args) {
    if (!startsWith(arg, "--")) stop("Unexpected argument: ", arg, call. = FALSE)
    key <- sub("^--", "", sub("=.*$", "", arg))
    if (key %in% flags && !grepl("=", arg, fixed = TRUE)) {
      result[[key]] <- TRUE
    } else if (key %in% names(defaults) && grepl("=", arg, fixed = TRUE)) {
      value <- sub("^[^=]*=", "", arg)
      if (!nzchar(value)) stop("Missing value for --", key, call. = FALSE)
      result[[key]] <- value
    } else {
      stop("Unknown or invalid option: ", arg, call. = FALSE)
    }
  }
  result
}
