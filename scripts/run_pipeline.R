args <- commandArgs(trailingOnly = FALSE)
file <- sub("^--file=", "", grep("^--file=", args, value = TRUE)[1])
root <- normalizePath(file.path(dirname(file), ".."), winslash = "/", mustWork = TRUE)
source(file.path(root, "R", "runtime.R"), encoding = "UTF-8")
load_project(root)

options <- parse_cli(commandArgs(trailingOnly = TRUE),
                     defaults = list(profile = "full", stages = "all", `run-id` = NULL,
                                     `config-dir` = "config", `artifacts-root` = NULL,
                                     `no-cache` = FALSE, help = FALSE),
                     flags = c("no-cache", "help"))
if (options$help) {
  cat("Usage: Rscript scripts/run_pipeline.R [--profile=full|smoke] [--run-id=ID]\n",
      "  [--stages=prepare,diagnostics,validate,evaluate,forecast,report,audit]\n",
      "  [--config-dir=config] [--artifacts-root=artifacts] [--no-cache]\n", sep = "")
  quit(save = "no", status = 0)
}
ctx <- new_run_context(root, run_id = options$`run-id`, profile = options$profile,
                       config_dir = options$`config-dir`, artifacts_root = options$`artifacts-root`)
if (options$`no-cache`) {
  ctx$config$runtime$cache_enabled <- FALSE
  ctx$config_hash <- fingerprint(ctx$config)
}
stages <- if (options$stages == "all") pipeline_stages else strsplit(options$stages, ",", fixed = TRUE)[[1]]
execute_pipeline(ctx, stages)
