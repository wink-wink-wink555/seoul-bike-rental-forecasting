read_config_json <- function(file) {
  if (!file.exists(file)) stop("Missing configuration: ", file, call. = FALSE)
  jsonlite::read_json(file, simplifyVector = FALSE)
}

require_fields <- function(x, fields, label) {
  missing <- setdiff(fields, names(x))
  if (length(missing)) stop(label, " is missing: ", paste(missing, collapse = ", "), call. = FALSE)
}

is_whole <- function(x, minimum = 0, maximum = Inf) {
  is.numeric(x) && length(x) == 1L && is.finite(x) &&
    x == floor(x) && x >= minimum && x <= maximum
}

is_flag <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)

validate_protocol <- function(p) {
  require_fields(p, c("protocol_version", "seed", "timezone", "horizon", "initial_end",
                      "validation_start", "validation_end", "test_start", "test_end",
                      "refit_weekday", "primary_metric", "seasonal_scale", "forecast_holiday"),
                 "Forecast protocol")
  if (!is_whole(p$seed, 1, .Machine$integer.max) ||
      !is_whole(p$horizon, 24, 24) || !is_whole(p$seasonal_scale, 168, 168) ||
      !is_whole(p$refit_weekday, 1, 7) || !is_whole(p$forecast_holiday, 0, 1)) {
    stop("Expected a 24-hour horizon, a 168-hour scaling lag and a valid seed/refit day.",
         call. = FALSE)
  }
  if (!identical(p$timezone, "Asia/Seoul") || !identical(p$primary_metric, "RMSE_all_hours")) {
    stop("The Seoul snapshot requires Asia/Seoul time and all-hours RMSE selection.",
         call. = FALSE)
  }
  fields <- c("initial_end", "validation_start", "validation_end", "test_start", "test_end")
  for (field in fields) {
    date <- suppressWarnings(as.Date(p[[field]], format = "%Y-%m-%d"))
    if (length(date) != 1L || is.na(date)) stop("Invalid date: ", field, call. = FALSE)
    p[[field]] <- date
  }
  if (p$validation_start != p$initial_end + 1L ||
      p$test_start != p$validation_end + 1L ||
      p$validation_end < p$validation_start || p$test_end < p$test_start ||
      p$initial_end < as.Date("2017-12-28") || p$test_end != as.Date("2018-11-30")) {
    stop("Training, validation and test periods must be contiguous and cover the fixed snapshot.",
         call. = FALSE)
  }
  p$seed <- as.integer(p$seed)
  p$horizon <- as.integer(p$horizon)
  p$refit_weekday <- as.integer(p$refit_weekday)
  p$seasonal_scale <- as.integer(p$seasonal_scale)
  p$forecast_holiday <- as.integer(p$forecast_holiday)
  p
}

validate_runtime <- function(r) {
  require_fields(r, c("artifacts_root", "arima_workers", "arima_timeout_seconds",
                      "rf_threads", "rf_trees", "rf_max_depth", "cache_enabled",
                      "plot_dpi", "smoke_days", "smoke_rf_trees"), "Runtime")
  ints <- c("arima_workers", "arima_timeout_seconds", "rf_threads", "rf_trees",
            "rf_max_depth", "plot_dpi", "smoke_days", "smoke_rf_trees")
  for (name in ints) {
    if (!is_whole(r[[name]], 1)) stop("Invalid runtime value: ", name, call. = FALSE)
    r[[name]] <- as.integer(r[[name]])
  }
  if (!is_flag(r$cache_enabled) || !is.character(r$artifacts_root) ||
      length(r$artifacts_root) != 1L || !nzchar(r$artifacts_root)) {
    stop("Invalid cache setting or artifacts root", call. = FALSE)
  }
  r
}

arima_spec <- function(x) {
  require_fields(x, c("id", "family", "search_group", "order", "seasonal_order",
                      "transform", "window_days", "daily_fourier_terms",
                      "weekly_fourier_terms", "weather_lag24", "weekend_interactions",
                      "calendar"), "ARIMA candidate")
  order <- unlist(x$order, use.names = FALSE)
  seasonal <- unlist(x$seasonal_order, use.names = FALSE)
  if (length(order) != 3L || length(seasonal) != 3L ||
      !all(vapply(c(order, seasonal), is_whole, logical(1))) ||
      !x$family %in% c("ARIMA", "SARIMA24", "DHR_ARIMA", "SARIMAX24") ||
      !x$search_group %in% c("initial", "refinement") ||
      !x$transform %in% c("raw", "log1p") ||
      !x$calendar %in% c("none", "fourier", "weekly") ||
      !is_whole(x$window_days, 0) || !is_whole(x$daily_fourier_terms, 0, 11) ||
      !is_whole(x$weekly_fourier_terms, 0, 83) ||
      !is_flag(x$weather_lag24) || !is_flag(x$weekend_interactions)) {
    stop("Invalid ARIMA candidate: ", x$id, call. = FALSE)
  }
  list(id = x$id, family = x$family, order = as.integer(order),
       seasonal = as.integer(seasonal), transform = x$transform,
       window = as.integer(x$window_days), K = as.integer(x$daily_fourier_terms),
       weather = x$weather_lag24, calendar = x$calendar,
       weekly_K = as.integer(x$weekly_fourier_terms),
       weekend_interactions = x$weekend_interactions)
}

rf_spec <- function(x) {
  require_fields(x, c("id", "window_days", "min_leaf_size", "feature_fraction",
                      "weather_lag24", "transform"), "Random forest candidate")
  if (!is_whole(x$window_days, 0) || !is_whole(x$min_leaf_size, 1) ||
      !is.numeric(x$feature_fraction) || length(x$feature_fraction) != 1L ||
      !is.finite(x$feature_fraction) || x$feature_fraction <= 0 || x$feature_fraction > 1 ||
      !is_flag(x$weather_lag24) || !x$transform %in% c("raw", "log1p")) {
    stop("Invalid random forest candidate: ", x$id, call. = FALSE)
  }
  list(id = x$id, window = as.integer(x$window_days),
       leaf = as.integer(x$min_leaf_size), fraction = x$feature_fraction,
       weather = x$weather_lag24, transform = x$transform)
}

named_specs <- function(specs) {
  ids <- vapply(specs, `[[`, character(1), "id")
  if (anyDuplicated(ids) || any(!grepl("^[A-Za-z0-9][A-Za-z0-9_-]+$", ids))) {
    stop("Candidate identifiers must be unique and file-name safe", call. = FALSE)
  }
  stats::setNames(specs, ids)
}

load_config <- function(config_dir, profile = "full") {
  if (!profile %in% c("full", "smoke")) stop("Unknown profile: ", profile, call. = FALSE)
  protocol <- validate_protocol(read_config_json(file.path(config_dir, "forecast_protocol.json")))
  runtime <- validate_runtime(read_config_json(file.path(config_dir, "runtime.json")))
  candidate_file <- read_config_json(file.path(config_dir, "model_candidates.json"))
  require_fields(candidate_file, c("arima", "random_forest"), "Model candidates")
  arima <- named_specs(lapply(candidate_file$arima, arima_spec))
  forest <- named_specs(lapply(candidate_file$random_forest, rf_spec))
  groups <- vapply(candidate_file$arima, `[[`, character(1), "search_group")
  initial <- names(arima)[groups == "initial"]
  refinement <- names(arima)[groups == "refinement"]
  if (!length(initial) || !length(forest)) stop("At least one candidate per model type is required")
  if (profile == "smoke") {
    initial <- initial[1L]
    refinement <- character()
    arima <- arima[initial]
    forest <- forest[1L]
    runtime$arima_workers <- runtime$rf_threads <- 1L
    runtime$rf_trees <- runtime$smoke_rf_trees
  }
  list(profile = profile, protocol = protocol, runtime = runtime,
       arima = arima, random_forest = forest, initial = initial, refinement = refinement)
}

is_historical_protocol <- function(ctx) {
  p <- ctx$config$protocol
  ctx$config$profile == "full" &&
    p$initial_end == as.Date("2018-07-31") && p$validation_start == as.Date("2018-08-01") &&
    p$validation_end == as.Date("2018-09-30") && p$test_start == as.Date("2018-10-01") &&
    p$test_end == as.Date("2018-11-30")
}

phase_days <- function(ctx, phase) {
  p <- ctx$config$protocol
  if (!phase %in% c("validation", "test")) stop("Unknown phase: ", phase)
  days <- seq(p[[paste0(phase, "_start")]], p[[paste0(phase, "_end")]], by = "day")
  if (ctx$config$profile == "smoke") head(days, ctx$config$runtime$smoke_days) else days
}
