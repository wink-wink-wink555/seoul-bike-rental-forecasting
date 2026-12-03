if (!nzchar(Sys.getenv("RENV_PATHS_ROOT"))) {
  Sys.setenv(RENV_PATHS_ROOT = file.path(getwd(), "renv", "cache-root"))
}
if (!nzchar(Sys.getenv("RENV_PATHS_SANDBOX"))) {
  Sys.setenv(RENV_PATHS_SANDBOX = file.path(Sys.getenv("RENV_PATHS_ROOT"), "sandbox"))
}
source("renv/activate.R")
