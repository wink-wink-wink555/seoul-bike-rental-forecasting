pipeline_stages <- c("prepare", "diagnostics", "validate", "evaluate", "forecast", "report", "audit")

stage_dependencies <- list(
  prepare = character(),
  diagnostics = "prepare",
  validate = "prepare",
  evaluate = c("prepare", "validate"),
  forecast = c("prepare", "validate"),
  report = c("diagnostics", "evaluate", "forecast"),
  audit = c("diagnostics", "evaluate", "forecast")
)

stage_complete <- function(manifest, stage) {
  status <- manifest$stages[[stage]]$status
  !is.null(status) && status %in% c("completed", "imported")
}

validate_stage_request <- function(stages, manifest) {
  if (!length(stages) || any(!stages %in% pipeline_stages) || anyDuplicated(stages) ||
      is.unsorted(match(stages, pipeline_stages))) {
    stop("Stages must be unique and ordered: ", paste(pipeline_stages, collapse = ", "), call. = FALSE)
  }
  available <- pipeline_stages[vapply(pipeline_stages, function(s) stage_complete(manifest, s), logical(1))]
  for (stage in stages) {
    missing <- setdiff(stage_dependencies[[stage]], available)
    if (length(missing)) stop("Stage '", stage, "' requires: ", paste(missing, collapse = ", "), call. = FALSE)
    available <- union(available, stage)
  }
  invisible(stages)
}

with_stage_log <- function(ctx, fn) {
  path <- artifact_path(ctx, "logs", "pipeline.log")
  sink(path, append = TRUE, split = TRUE)
  on.exit(sink(), add = TRUE)
  write_condition <- function(level, condition) {
    cat(utc_now(), " | ", level, " | ", trimws(conditionMessage(condition)), "\n",
        file = path, append = TRUE, sep = "")
  }
  withCallingHandlers(fn(ctx),
                      message = function(m) write_condition("INFO", m),
                      warning = function(w) write_condition("WARN", w))
}

execute_pipeline <- function(ctx, stages = pipeline_stages) {
  manifest <- initialize_run(ctx)
  if (!identical(manifest$profile, ctx$config$profile) ||
      !identical(manifest$configuration_md5, ctx$config_hash)) {
    stop("Run configuration differs from the saved configuration. Choose a new run ID.", call. = FALSE)
  }
  computational <- setdiff(stages, c("report", "audit"))
  if (length(computational) && manifest$source != "pipeline") {
    stop("Imported runs can only regenerate summaries and audits. Choose a new run ID to train models.",
         call. = FALSE)
  }
  if (length(computational) && !identical(manifest$source_md5, ctx$code_hash)) {
    stop("Source files have changed since this run was initialized. Choose a new run ID.", call. = FALSE)
  }
  if (length(computational) && !identical(manifest$environment_md5, ctx$environment_hash)) {
    stop("Runtime dependencies have changed since this run was initialized. Choose a new run ID.", call. = FALSE)
  }
  validate_stage_request(stages, manifest)
  functions <- list(prepare = prepare_data, diagnostics = run_diagnostics, validate = validate_models,
                    evaluate = evaluate_models, forecast = forecast_next_day,
                    report = write_run_summary, audit = run_audit)
  log_event(ctx, paste("Run", ctx$run_id, "profile", ctx$config$profile,
                       "stages", paste(stages, collapse = ",")))
  manifest$status <- "running"
  save_manifest(ctx, manifest)
  for (stage in stages) {
    if (stage_complete(manifest, stage) && !stage %in% c("report", "audit")) {
      log_event(ctx, paste("Skipping completed stage:", stage))
      next
    }
    started <- utc_now()
    manifest$stages[[stage]] <- list(status = "running", started_at_utc = started)
    save_manifest(ctx, manifest)
    log_event(ctx, paste("Starting", stage))
    failure <- tryCatch({
      with_stage_log(ctx, functions[[stage]])
      NULL
    }, error = function(e) e)
    if (!is.null(failure)) {
      manifest$stages[[stage]] <- list(status = "failed", started_at_utc = started,
                                       finished_at_utc = utc_now(), error = conditionMessage(failure))
      manifest$status <- "failed"
      save_manifest(ctx, manifest)
      log_event(ctx, paste(stage, conditionMessage(failure), sep = ": "), level = "ERROR")
      stop(failure)
    }
    manifest$stages[[stage]] <- list(status = "completed", started_at_utc = started,
                                     finished_at_utc = utc_now(), source_md5 = ctx$code_hash,
                                     environment_md5 = ctx$environment_hash)
    if (stage == "prepare") manifest$data_md5 <- unname(tools::md5sum(raw_file(ctx)))
    save_manifest(ctx, manifest)
    log_event(ctx, paste("Completed", stage))
  }
  required <- setdiff(pipeline_stages, "report")
  manifest$status <- if (all(vapply(required, function(stage) stage_complete(manifest, stage), logical(1)))) {
    "completed"
  } else "partial"
  save_manifest(ctx, manifest)
  log_event(ctx, paste("Run status:", manifest$status, "|", ctx$run_dir))
  invisible(manifest)
}
