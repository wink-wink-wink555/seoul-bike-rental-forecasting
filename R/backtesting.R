refit_required <- function(day, fitted, protocol) {
  is.null(fitted) || as.integer(format(day, "%u")) == protocol$refit_weekday
}

run_arima_origins <- function(engine, spec, days, phase) {
  name <- paste0(phase, "_", spec$id, "_", fingerprint(as.character(days)), ".rds")
  cached <- read_cache(engine, name)
  if (!is.null(cached) && identical(cached$hash, engine$signature) &&
      identical(cached$days, days) && isTRUE(cached$complete)) return(cached)
  data <- engine$data
  result <- refits <- list()
  errors <- character()
  fitted <- NULL
  for (j in seq_along(days)) {
    day <- days[j]
    origin <- forecast_origin(data, day)
    if (refit_required(day, fitted, engine$protocol)) {
      fitted <- tryCatch(fit_arima(engine, origin, spec), error = function(e) e)
      if (inherits(fitted, "error")) {
        errors <- paste(day, conditionMessage(fitted))
        break
      }
      refits[[length(refits) + 1L]] <- data.frame(
        candidate = spec$id, forecast_day = as.character(day), training_start_index = fitted$start,
        training_end_index = origin, training_n = origin - fitted$start + 1L,
        AIC = AIC(fitted$fit), AICc = fitted$fit$aicc, BIC = BIC(fitted$fit),
        optimizer_code = 0, warnings = paste(unique(fitted$warnings), collapse = "; "),
        dropped_columns = paste(fitted$dropped_columns, collapse = "; "), estimation = fitted$estimation)
    }
    pp <- tryCatch(predict_arima(engine, origin, spec, fitted), error = function(e) e)
    if (inherits(pp, "error")) {
      errors <- paste(day, conditionMessage(pp))
      break
    }
    pp$model <- spec$family
    pp$candidate <- spec$id
    pp$origin_index <- origin
    pp$horizon <- seq_len(engine$protocol$horizon)
    pp$forecast_day <- as.character(day)
    pp$timestamp <- format(data$timestamp[pp$index], "%Y-%m-%d %H:%M:%S",
                           tz = engine$protocol$timezone)
    pp$actual <- data$count[pp$index]
    pp$operating <- data$operating[pp$index]
    result[[j]] <- pp
    if (j %% 14L == 0L) message(phase, " ", spec$id, ": ", j, "/", length(days), " days")
  }
  out <- list(hash = engine$signature, days = days,
              predictions = if (length(result)) do.call(rbind, result) else data.frame(),
              refits = if (length(refits)) do.call(rbind, refits) else data.frame(),
              errors = errors, complete = length(result) == length(days))
  write_cache(engine, name, out)
  out
}

arima_worker <- function(spec, engine, days, phase) {
  message("Starting ", phase, ": ", spec$id)
  run_arima_origins(engine, spec, days, phase)
}

run_arima_batch <- function(ctx, engine, specs, days, phase) {
  workers <- min(ctx$config$runtime$arima_workers, length(specs))
  if (workers <= 1L) return(lapply(specs, arima_worker, engine = engine, days = days, phase = phase))
  cl <- parallel::makePSOCKcluster(workers, outfile = artifact_path(ctx, "logs", paste0(phase, "_workers.log")))
  on.exit(parallel::stopCluster(cl), add = TRUE)
  parallel::clusterCall(cl, function(libs, tz) {
    .libPaths(libs)
    Sys.setenv(TZ = tz)
    if (.Platform$OS.type == "windows") suppressWarnings(Sys.setlocale("LC_CTYPE", ".UTF-8"))
    Sys.setlocale("LC_TIME", "C")
    Sys.setlocale("LC_COLLATE", "C")
    Sys.setenv(LANGUAGE = "en")
    NULL
  }, .libPaths(), engine$protocol$timezone)
  exports <- c("forecast_origin", "calendar_for_indices", "fourier_terms", "design_matrix",
               "differenced_xreg", "training_indices", "fit_arima", "predict_arima",
               "refit_required", "run_arima_origins", "arima_worker", "fingerprint",
               "cache_path", "read_cache", "write_cache", "atomic_write")
  parallel::clusterExport(cl, exports, envir = environment(run_arima_batch))
  out <- parallel::parLapplyLB(cl, specs, arima_worker, engine = engine, days = days, phase = phase)
  names(out) <- names(specs)
  out
}

run_rf_origins <- function(engine, spec, days, phase) {
  name <- paste0(phase, "_", spec$id, "_", fingerprint(as.character(days)), ".rds")
  cached <- read_cache(engine, name)
  if (!is.null(cached) && identical(cached$hash, engine$signature) &&
      identical(cached$days, days) && isTRUE(cached$complete)) return(cached)
  records <- refits <- list()
  errors <- character()
  bundle <- NULL
  for (j in seq_along(days)) {
    day <- days[j]
    if (refit_required(day, bundle, engine$protocol)) {
      bundle <- tryCatch(fit_rf(engine, spec, day), error = function(e) e)
      if (inherits(bundle, "error")) {
        errors <- paste(day, conditionMessage(bundle))
        break
      }
      refits[[length(refits) + 1L]] <- data.frame(
        candidate = spec$id, forecast_day = as.character(day), training_n = bundle$training_n,
        trees = engine$trees, backend = "R ranger")
    }
    z <- rf_features(engine$data, day, engine$protocol)
    pp <- tryCatch(predict_rf(bundle, z, engine$threads), error = function(e) e)
    if (inherits(pp, "error")) {
      errors <- paste(day, conditionMessage(pp))
      break
    }
    z <- z[, c("index", "origin_index", "horizon", "forecast_day", "timestamp", "actual", "operating")]
    z$prediction <- pp
    z$model <- "RandomForest"
    z$candidate <- spec$id
    records[[j]] <- z
    if (j %% 14L == 0L) message(phase, " ", spec$id, ": ", j, "/", length(days), " days")
  }
  out <- list(hash = engine$signature, days = days,
              predictions = if (length(records)) do.call(rbind, records) else data.frame(),
              refits = if (length(refits)) do.call(rbind, refits) else data.frame(),
              errors = errors, complete = length(records) == length(days))
  write_cache(engine, name, out)
  out
}

export_backtest <- function(runs, scale, phase) {
  good <- runs[vapply(runs, function(r) isTRUE(r$complete), logical(1))]
  if (!length(good)) stop("No completed candidates in ", phase)
  scores <- do.call(rbind, lapply(names(good), function(id) {
    z <- score_predictions(good[[id]]$predictions, scale)
    z$candidate <- id
    z
  }))
  failures <- do.call(rbind, lapply(names(runs), function(id) {
    if (isTRUE(runs[[id]]$complete)) return(NULL)
    data.frame(candidate = id, phase = phase, reason = paste(runs[[id]]$errors, collapse = "; "))
  }))
  if (is.null(failures)) failures <- data.frame(candidate = character(), phase = character(), reason = character())
  list(metrics = scores, predictions = do.call(rbind, lapply(good, `[[`, "predictions")),
       refits = do.call(rbind, lapply(runs, `[[`, "refits")), failures = failures)
}

weekday_coverage <- function(predictions, include_family = FALSE) {
  do.call(rbind, lapply(split(predictions, predictions$candidate), function(g) {
    do.call(rbind, lapply(split(g, as.integer(format(as.Date(g$forecast_day), "%u"))), function(z) {
      row <- data.frame(candidate = z$candidate[1], weekday = as.integer(format(as.Date(z$forecast_day[1]), "%u")),
                        forecast_days = length(unique(z$forecast_day)), hours = nrow(z))
      if (include_family) row$family <- z$model[1]
      row
    }))
  }))
}
