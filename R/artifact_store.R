artifact_areas <- c("data", "metadata", "metrics", "predictions", "models",
                    "diagnostics", "audit", "plots", "reports", "logs")

new_run_context <- function(root, run_id = NULL, profile = "full",
                            config_dir = "config", artifacts_root = NULL) {
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  cfg <- load_config(path_from_root(root, config_dir), profile)
  if (is.null(artifacts_root)) artifacts_root <- cfg$runtime$artifacts_root
  artifact_root <- path_from_root(root, artifacts_root)
  if (is.null(run_id)) {
    run_id <- paste(profile, format(Sys.time(), "%Y%m%d-%H%M%S", tz = "UTC"), Sys.getpid(), sep = "-")
  }
  if (length(run_id) != 1L || !grepl("^[A-Za-z0-9][A-Za-z0-9_-]{0,95}$", run_id)) {
    stop("Invalid run identifier: ", run_id, call. = FALSE)
  }
  run_dir <- file.path(artifact_root, "runs", run_id)
  Sys.setenv(TZ = cfg$protocol$timezone)
  set.seed(cfg$protocol$seed)
  environment_hash <- fingerprint(list(r = R.version.string, packages = runtime_dependency_versions()))
  list(root = root, run_id = run_id, run_dir = run_dir, artifact_root = artifact_root,
       config = cfg, config_hash = fingerprint(cfg), code_hash = code_fingerprint(root),
       environment_hash = environment_hash)
}

create_run_dirs <- function(ctx) {
  for (area in artifact_areas) {
    dir.create(file.path(ctx$run_dir, area), recursive = TRUE, showWarnings = FALSE)
  }
  invisible(ctx)
}

artifact_path <- function(ctx, area, ...) {
  if (!area %in% artifact_areas) stop("Unknown artifact area: ", area)
  file.path(ctx$run_dir, area, ...)
}

raw_file <- function(ctx, name = "SeoulBikeData.csv") file.path(ctx$root, "data", "raw", name)

reference_file <- function(ctx, name) file.path(ctx$root, "data", "reference", "v1", name)

atomic_write <- function(path, writer) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = ".write-", tmpdir = dirname(path))
  on.exit(unlink(tmp), add = TRUE)
  writer(tmp)
  if (!suppressWarnings(file.rename(tmp, path))) {
    if (!file.copy(tmp, path, overwrite = TRUE)) stop("Unable to write ", path)
  }
  invisible(path)
}

write_csv <- function(ctx, area, name, x) {
  atomic_write(artifact_path(ctx, area, name), function(p) {
    utils::write.csv(x, p, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  })
}

read_csv <- function(ctx, area, name, ...) {
  path <- artifact_path(ctx, area, name)
  if (!file.exists(path)) stop("Required artifact is missing: ", area, "/", name, call. = FALSE)
  utils::read.csv(path, fileEncoding = "UTF-8", check.names = FALSE, ...)
}

read_reference <- function(ctx, name) {
  utils::read.csv(reference_file(ctx, name), fileEncoding = "UTF-8", check.names = FALSE)
}

write_json <- function(ctx, area, name, x) {
  atomic_write(artifact_path(ctx, area, name), function(p) {
    jsonlite::write_json(x, p, auto_unbox = TRUE, pretty = TRUE, digits = NA, null = "null")
  })
}

read_json <- function(ctx, area, name) {
  jsonlite::read_json(artifact_path(ctx, area, name), simplifyVector = TRUE)
}

write_rds <- function(ctx, area, name, x) {
  atomic_write(artifact_path(ctx, area, name), function(p) saveRDS(x, p))
}

read_rds <- function(ctx, area, name) readRDS(artifact_path(ctx, area, name))

write_text <- function(ctx, area, name, lines) {
  atomic_write(artifact_path(ctx, area, name), function(p) {
    writeLines(enc2utf8(lines), p, useBytes = TRUE)
  })
}

manifest_path <- function(ctx) artifact_path(ctx, "metadata", "run_manifest.json")

read_manifest <- function(ctx) {
  if (!file.exists(manifest_path(ctx))) stop("No manifest for run ", ctx$run_id, call. = FALSE)
  jsonlite::read_json(manifest_path(ctx), simplifyVector = FALSE)
}

save_manifest <- function(ctx, manifest) {
  manifest$updated_at_utc <- utc_now()
  write_json(ctx, "metadata", "run_manifest.json", manifest)
}

initialize_run <- function(ctx, source = "pipeline", imported_stages = character()) {
  if (file.exists(manifest_path(ctx))) return(read_manifest(ctx))
  create_run_dirs(ctx)
  metadata <- list(schema_version = 1L, run_id = ctx$run_id, profile = ctx$config$profile,
                   source = source, status = "initialized", created_at_utc = utc_now(),
                   configuration_md5 = ctx$config_hash, source_md5 = ctx$code_hash,
                   environment_md5 = ctx$environment_hash,
                   data_md5 = if (file.exists(raw_file(ctx))) unname(tools::md5sum(raw_file(ctx))) else NULL,
                   r_version = R.version.string, stages = list())
  for (stage in imported_stages) {
    metadata$stages[[stage]] <- list(status = "imported")
  }
  write_json(ctx, "metadata", "resolved_config.json", ctx$config)
  save_manifest(ctx, metadata)
  if (source == "pipeline") {
    p <- ctx$config$protocol
    write_csv(ctx, "metadata", "forecast_protocol.csv",
              data.frame(item = names(p), value = vapply(p, as.character, character(1))))
    write_csv(ctx, "metadata", "r_package_versions.csv", package_versions())
    versions <- runtime_dependency_versions()
    write_csv(ctx, "metadata", "dependency_versions.csv",
              data.frame(package = names(versions), version = unname(versions)))
    write_text(ctx, "metadata", "r_session_info.txt", capture.output(sessionInfo()))
  }
  metadata
}

log_event <- function(ctx, message, level = "INFO") {
  dir.create(artifact_path(ctx, "logs"), recursive = TRUE, showWarnings = FALSE)
  line <- paste(utc_now(), level, message, sep = " | ")
  cat(line, "\n", file = artifact_path(ctx, "logs", "pipeline.log"), append = TRUE, sep = "")
  cat(line, "\n", sep = "")
}

cache_path <- function(engine, name) {
  file.path(engine$cache_dir, name)
}

read_cache <- function(engine, name) {
  if (!engine$cache_enabled) return(NULL)
  path <- cache_path(engine, name)
  if (!file.exists(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) NULL)
}

write_cache <- function(engine, name, value) {
  if (engine$cache_enabled) {
    atomic_write(cache_path(engine, name), function(p) saveRDS(value, p))
  }
  invisible(value)
}
