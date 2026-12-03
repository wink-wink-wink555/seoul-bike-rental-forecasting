new_rf_engine <- function(ctx, data) {
  cfg <- ctx$config
  days <- seq(min(data$date) + 14L, max(data$date), by = "day")
  frame <- do.call(rbind, lapply(seq_along(days), function(i) {
    rf_features(data, days[i], cfg$protocol)
  }))
  excluded <- c("index", "origin_index", "horizon", "max_source_index",
                "forecast_day", "timestamp", "actual", "operating")
  columns <- setdiff(names(frame), excluded)
  stopifnot(!any(c("actual", "count", "operating", "functioning_day", "season") %in% columns))
  signature <- fingerprint(list(
    data = unname(tools::md5sum(artifact_path(ctx, "data", "seoul_hourly.csv"))),
    protocol = cfg$protocol, specs = cfg$random_forest, trees = cfg$runtime$rf_trees,
    max_depth = cfg$runtime$rf_max_depth, threads = cfg$runtime$rf_threads,
    code = code_fingerprint(ctx$root, c("random_forest_models.R", "feature_engineering.R",
                                        "backtesting.R", "data_validation.R", "artifact_store.R")),
    environment = ctx$environment_hash))
  list(data = data, frame = frame, columns = columns, protocol = cfg$protocol,
       trees = cfg$runtime$rf_trees, max_depth = cfg$runtime$rf_max_depth,
       threads = cfg$runtime$rf_threads, signature = signature,
       cache_enabled = cfg$runtime$cache_enabled,
       cache_dir = file.path(ctx$artifact_root, "cache", "random_forest", signature))
}

rf_cols_for <- function(engine, spec) {
  if (spec$weather) return(engine$columns)
  engine$columns[!grepl("_lag24$", engine$columns) | grepl("^count_", engine$columns)]
}

fit_rf <- function(engine, spec, day) {
  day <- as.Date(day)
  name <- file.path("fits", paste0(spec$id, "_", day, ".rds"))
  cached <- read_cache(engine, name)
  if (!is.null(cached) && identical(cached$hash, engine$signature)) return(cached)
  training <- engine$frame[as.Date(engine$frame$forecast_day) < day, ]
  if (spec$window > 0L) {
    training <- training[as.Date(training$forecast_day) >= day - spec$window, ]
  }
  origin <- forecast_origin(engine$data, day)
  stopifnot(nrow(training) > 0L, max(training$index) <= origin)
  cols <- rf_cols_for(engine, spec)
  target <- training$actual
  if (spec$transform == "log1p") target <- log1p(target)
  model <- ranger::ranger(
    x = training[, cols, drop = FALSE], y = target, num.trees = engine$trees,
    min.node.size = as.integer(2 * spec$leaf), min.bucket = as.integer(spec$leaf),
    mtry = max(1L, as.integer(floor(spec$fraction * length(cols)))), max.depth = engine$max_depth,
    importance = "impurity", write.forest = TRUE, replace = TRUE, sample.fraction = 1,
    num.threads = engine$threads, seed = engine$protocol$seed)
  out <- list(model = model, columns = cols, spec = spec, training_n = nrow(training),
              trained_before = as.character(day), hash = engine$signature,
              backend = "R ranger", trees = engine$trees)
  write_cache(engine, name, out)
  out
}

predict_rf <- function(bundle, features, threads = 1L) {
  p <- as.numeric(predict(bundle$model, data = features[, bundle$columns, drop = FALSE],
                          num.threads = threads)$predictions)
  if (bundle$spec$transform == "log1p") p <- expm1(p)
  pmax(0, p)
}
