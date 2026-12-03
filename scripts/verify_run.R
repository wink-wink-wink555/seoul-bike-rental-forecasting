args <- commandArgs(trailingOnly = FALSE)
file <- sub("^--file=", "", grep("^--file=", args, value = TRUE)[1])
root <- normalizePath(file.path(dirname(file), ".."), winslash = "/", mustWork = TRUE)
source(file.path(root, "R", "runtime.R"), encoding = "UTF-8")
load_project(root)
opts <- parse_cli(commandArgs(trailingOnly = TRUE),
                  list(`run-id` = NULL, profile = "full", `config-dir` = "config",
                       `artifacts-root` = NULL, `no-cache` = FALSE), flags = "no-cache")
if (is.null(opts$`run-id`)) stop("Pass --run-id=ID to verify an existing run.", call. = FALSE)
ctx <- new_run_context(root, opts$`run-id`, opts$profile, opts$`config-dir`, opts$`artifacts-root`)
if (opts$`no-cache`) {
  ctx$config$runtime$cache_enabled <- FALSE
  ctx$config_hash <- fingerprint(ctx$config)
}
invisible(read_manifest(ctx))
execute_pipeline(ctx, "audit")
