args <- commandArgs(trailingOnly = FALSE)
file <- sub("^--file=", "", grep("^--file=", args, value = TRUE)[1])
root <- normalizePath(file.path(dirname(file), ".."), winslash = "/", mustWork = TRUE)
setwd(root)
options(repos = c(CRAN = "https://cloud.r-project.org"))
if (!nzchar(Sys.getenv("RENV_PATHS_ROOT"))) {
  Sys.setenv(RENV_PATHS_ROOT = file.path(root, "renv", "cache-root"))
}
if (!nzchar(Sys.getenv("RENV_PATHS_SANDBOX"))) {
  Sys.setenv(RENV_PATHS_SANDBOX = file.path(Sys.getenv("RENV_PATHS_ROOT"), "sandbox"))
}
local_library <- file.path(root, ".Rlib")
if (dir.exists(local_library)) .libPaths(c(local_library, .libPaths()))
if (!requireNamespace("renv", quietly = TRUE)) {
  dir.create(local_library, showWarnings = FALSE)
  install.packages("renv", lib = local_library)
  .libPaths(c(local_library, .libPaths()))
}
renv::restore(project = root, prompt = FALSE)
message("Dependency restore complete. Run scripts/run_tests.R to check the project.")
