forecast_next_day <- function(ctx) {
  data <- read_hourly(ctx)
  selected <- read_rds(ctx, "models", "selected_arima_specs.rds")
  engine <- new_arima_engine(ctx, data)
  day <- max(data$date) + 1L
  origin <- nrow(data)
  hours <- seq(max(data$timestamp) + 3600, by = "hour", length.out = ctx$config$protocol$horizon)
  timestamp <- format(hours, "%Y-%m-%d %H:%M:%S", tz = ctx$config$protocol$timezone)
  predictions <- lapply(names(selected), function(name) {
    spec <- selected[[name]]
    object <- fit_arima(engine, origin, spec)
    write_rds(ctx, "models", model_filename(name, "final"), object)
    write_text(ctx, "models", paste0(tolower(name), "_final_summary.txt"), capture.output(print(object$fit)))
    p <- predict_arima(engine, origin, spec, object)
    p$model <- name
    p$timestamp <- timestamp
    p$horizon <- seq_len(ctx$config$protocol$horizon)
    p
  })
  forest <- new_rf_engine(ctx, data)
  spec <- selected_rf_spec(ctx)
  bundle <- fit_rf(forest, spec, day)
  write_rds(ctx, "models", model_filename("RandomForest", "final"), bundle)
  f <- rf_features(data, day, ctx$config$protocol)
  f$prediction <- predict_rf(bundle, f, forest$threads)
  write_csv(ctx, "predictions", "rf_future_24h.csv", f[, c("timestamp", "horizon", "prediction")])
  f$model <- "RandomForest"
  columns <- c("model", "timestamp", "horizon", "prediction", "lo80", "hi80", "lo95", "hi95")
  out <- do.call(rbind, lapply(c(predictions, list(f)), function(x) {
    for (name in setdiff(columns, names(x))) x[[name]] <- NA_real_
    x[, columns]
  }))
  write_csv(ctx, "predictions", "future_24h_forecasts.csv", out)
  message("Forecasts written for ", day, " (", ctx$config$protocol$timezone, ")")
  invisible(out)
}
