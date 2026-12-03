model_palette <- c(Naive24 = "#88949E", Naive168 = "#B18D47", ARIMA = "#8F68A6",
                   SARIMA24 = "#D75D43", DHR_ARIMA = "#247BA0", SARIMAX24 = "#3456A4",
                   RandomForest = "#16846F", Mean7 = "#A06F2D", Median7 = "#BE9849",
                   DayTypeMean28 = "#667743")

plot_theme <- function() {
  ggplot2::theme_minimal(base_size = 11, base_family = "sans") +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14),
                   plot.subtitle = ggplot2::element_text(size = 9, colour = "#52616B"),
                   legend.position = "bottom", legend.title = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank())
}

save_plot <- function(ctx, p, name, caption, group, width = 10, height = 5.8) {
  file <- paste0(name, ".png")
  dpi <- ctx$config$runtime$plot_dpi
  atomic_write(artifact_path(ctx, "plots", file), function(path) {
    args <- list(filename = path, plot = p, width = width, height = height, dpi = dpi,
                 bg = "white", device = grDevices::png, family = "sans")
    if (capabilities("cairo")) args$type <- "cairo"
    do.call(ggplot2::ggsave, args)
  })
  data.frame(file = file, group = group, caption = caption,
             width_inches = width, height_inches = height, dpi = dpi)
}

plot_data_overview <- function(ctx, d, add) {
  p <- ctx$config$protocol
  train <- d[d$date <= p$initial_end, ]
  op <- train[train$operating == 1, ]
  daily <- read_csv(ctx, "data", "seoul_daily.csv")
  daily$date <- as.Date(daily$date)
  add(ggplot2::ggplot(daily, ggplot2::aes(date, rentals)) +
        ggplot2::geom_line(colour = "#247BA0", linewidth = .55) +
        ggplot2::geom_vline(xintercept = c(p$validation_start, p$test_start), linetype = 2, colour = "#D75D43") +
        ggplot2::geom_point(data = daily[daily$operating_hours < 24, ], colour = "#D75D43", size = 1.6) +
        ggplot2::labs(title = "Daily rentals and evaluation split",
                      subtitle = "Dashed lines: validation and test start; red points: days with closures",
                      x = "Date", y = "Rentals per day"),
      "daily_overview", "Daily totals, evaluation boundaries and closures", "data")
  week <- train[train$date >= as.Date("2018-06-04") & train$date <= as.Date("2018-06-10"), ]
  if (!nrow(week)) week <- head(train, 168)
  add(ggplot2::ggplot(week, ggplot2::aes(timestamp, count)) +
        ggplot2::geom_line(colour = "#247BA0") +
        ggplot2::labs(title = "Hourly rentals in a training week", x = "Seoul local time", y = "Rentals per hour"),
      "hourly_example", "Example week from initial training", "data")

  profile <- read_csv(ctx, "diagnostics", "hourly_profile_training.csv")
  add(ggplot2::ggplot(profile, ggplot2::aes(hour, count, colour = day_type)) +
        ggplot2::geom_line(linewidth = .9) + ggplot2::geom_point(size = 1.5) +
        ggplot2::scale_x_continuous(breaks = seq(0, 23, 3)) +
        ggplot2::labs(title = "Weekday and weekend demand profiles",
                      subtitle = "Operating hours in the initial training period",
                      x = "Hour of day", y = "Mean rentals per hour"),
      "hourly_profiles", "Training demand profiles by day type", "data")
  heat <- aggregate(count ~ weekday + hour, op, mean)
  add(ggplot2::ggplot(heat, ggplot2::aes(hour, factor(weekday), fill = count)) +
        ggplot2::geom_tile() + ggplot2::scale_fill_gradient(low = "#EFF7FA", high = "#175E79") +
        ggplot2::scale_y_discrete(labels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")) +
        ggplot2::labs(title = "Demand by weekday and hour", subtitle = "Initial training, operating hours only",
                      x = "Hour of day", y = "Weekday"),
      "weekday_hour_heatmap", "Mean rentals by weekday and hour", "data")
  add(ggplot2::ggplot(d[d$operating == 1, ], ggplot2::aes(month, count)) +
        ggplot2::geom_boxplot(fill = "#BBDDE6", outlier.alpha = .12, outlier.size = .6) +
        ggplot2::labs(title = "Monthly distribution of hourly rentals",
                      subtitle = "Operating hours only; one observation year",
                      x = "Month", y = "Rentals per hour") +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 35, hjust = 1)),
      "monthly_distribution", "Monthly operating-hour distributions", "data")
  add(ggplot2::ggplot(op, ggplot2::aes(temperature, count)) +
        ggplot2::geom_point(alpha = .08, size = .55, colour = "#247BA0") +
        ggplot2::geom_smooth(method = "loess", formula = y ~ x, se = FALSE, colour = "#D75D43") +
        ggplot2::labs(title = "Temperature and rental demand", subtitle = "Training data; descriptive relationship only",
                      x = "Temperature (degrees C)", y = "Rentals per hour"),
      "temperature_relationship", "Training demand and temperature", "data")
  op$rain_group <- ifelse(op$rainfall > 0, "Rain", "No rain")
  add(ggplot2::ggplot(op, ggplot2::aes(rain_group, count, fill = rain_group)) +
        ggplot2::geom_boxplot(outlier.alpha = .18) + ggplot2::guides(fill = "none") +
        ggplot2::labs(title = "Rentals under observed rainfall conditions",
                      subtitle = "Training data; descriptive comparison, not a causal effect",
                      x = "Rainfall status", y = "Rentals per hour"),
      "rainfall_relationship", "Training rainfall groups", "data", width = 8)
  add(ggplot2::ggplot(d, ggplot2::aes(date, hour, fill = factor(operating))) +
        ggplot2::geom_tile() +
        ggplot2::scale_fill_manual(values = c("0" = "#D75D43", "1" = "#E4EDF0"),
                                   labels = c("Closed", "Operating")) +
        ggplot2::labs(title = "Operating status and structural zeros",
                      subtitle = "All 295 zero-rental hours occurred during closures",
                      x = "Date", y = "Hour of day"),
      "operating_status", "Hourly operating status across the snapshot", "data")

  cmp <- read_csv(ctx, "diagnostics", "mstl_training_components.csv")
  cmp$timestamp <- as.POSIXct(cmp$timestamp, tz = p$timezone)
  long <- do.call(rbind, lapply(setdiff(names(cmp), "timestamp"), function(name) {
    data.frame(timestamp = cmp$timestamp, component = name, value = cmp[[name]])
  }))
  add(ggplot2::ggplot(long, ggplot2::aes(timestamp, value)) +
        ggplot2::geom_line(linewidth = .25, colour = "#247BA0") +
        ggplot2::facet_grid(component ~ ., scales = "free_y") +
        ggplot2::labs(title = "Multiple seasonal decomposition of training data",
                      subtitle = "MSTL on log(1 + rentals), with 24- and 168-hour periods",
                      x = "Seoul local time", y = "Component"),
      "mstl_training", "Training-only daily and weekly decomposition", "diagnostics", height = 9)
  dist <- rbind(data.frame(value = train$count, transform = "Original rentals"),
                data.frame(value = log1p(train$count), transform = "log(1 + rentals)"))
  add(ggplot2::ggplot(dist, ggplot2::aes(value)) +
        ggplot2::geom_histogram(bins = 50, fill = "#247BA0", colour = "white") +
        ggplot2::facet_wrap(~ transform, scales = "free") +
        ggplot2::labs(title = "Training distributions before and after transformation",
                      x = "Value", y = "Number of hours"),
      "training_distributions", "Raw and log-transformed training values", "diagnostics")
}

plot_stationarity <- function(ctx, d, add) {
  train <- d[d$date <= ctx$config$protocol$initial_end, ]
  series <- training_series(d, ctx$config$protocol)
  corr <- read_csv(ctx, "diagnostics", "acf_pacf_training.csv")
  for (name in c("log1p", "diff24", "diff1_diff24")) {
    cc <- corr[corr$series == name, ]
    bound <- 1.96 / sqrt(length(series[[name]]))
    add(ggplot2::ggplot(cc, ggplot2::aes(lag, value)) +
          ggplot2::geom_segment(ggplot2::aes(xend = lag, y = 0, yend = value), colour = "#247BA0", linewidth = .3) +
          ggplot2::geom_hline(yintercept = c(-bound, bound), linetype = 2, colour = "#D75D43") +
          ggplot2::geom_vline(xintercept = c(24, 168, 336), linetype = 3, colour = "#88949E") +
          ggplot2::facet_grid(function_type ~ .) +
          ggplot2::scale_x_continuous(breaks = c(1, 24, 48, 72, 168, 240, 336)) +
          ggplot2::labs(title = paste("Training ACF and PACF:", name),
                        subtitle = "Daily, weekly and fortnightly lags marked; bounds are approximate",
                        x = "Lag (hours)", y = "Correlation"),
        paste0("acf_pacf_", name), paste("Training ACF/PACF for", name), "diagnostics", height = 7)
  }
  dif <- do.call(rbind, lapply(c("log1p", "diff1", "diff24", "diff1_diff24"), function(name) {
    v <- series[[name]]
    data.frame(timestamp = tail(train$timestamp, length(v)), value = v, transform = name)
  }))
  add(ggplot2::ggplot(dif, ggplot2::aes(timestamp, value)) +
        ggplot2::geom_line(linewidth = .25, colour = "#247BA0") +
        ggplot2::facet_grid(transform ~ ., scales = "free_y") +
        ggplot2::labs(title = "Log transformation and differencing", x = "Time", y = "Transformed value"),
      "differencing_comparison", "Training series after differencing", "diagnostics", height = 8)
}

plot_score_comparison <- function(tab, title) {
  tab$subset <- ifelse(tab$subset == "all", "All hours (primary)", "Operating hours (retrospective)")
  long <- rbind(data.frame(tab[, c("model", "subset")], metric = "MAE", value = tab$MAE),
                data.frame(tab[, c("model", "subset")], metric = "RMSE", value = tab$RMSE))
  ggplot2::ggplot(long, ggplot2::aes(model, value, fill = model)) +
    ggplot2::geom_col(show.legend = FALSE) + ggplot2::scale_fill_manual(values = model_palette) +
    ggplot2::facet_grid(metric ~ subset, scales = "free_y") +
    ggplot2::labs(title = title, x = "Model", y = "Error (rentals/hour)") +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 35, hjust = 1))
}

plot_test_window <- function(predictions, models, start, end, timezone, title) {
  z <- predictions[predictions$model %in% models & as.Date(predictions$forecast_day) >= as.Date(start) &
                      as.Date(predictions$forecast_day) <= as.Date(end), ]
  if (!nrow(z)) return(NULL)
  z$timestamp <- as.POSIXct(z$timestamp, tz = timezone)
  actual <- z[!duplicated(z$index), ]
  ggplot2::ggplot(z, ggplot2::aes(timestamp, prediction, colour = model)) +
    ggplot2::geom_line(linewidth = .6) +
    ggplot2::geom_line(data = actual, ggplot2::aes(timestamp, actual), inherit.aes = FALSE,
                       colour = "#172B3A", linewidth = .6) +
    ggplot2::scale_colour_manual(values = model_palette) +
    ggplot2::labs(title = title, subtitle = "Dark line: actual rentals; forecasts issued at 23:00 the previous day",
                  x = "Seoul local time", y = "Rentals per hour")
}

plot_evaluation <- function(ctx, d, add) {
  p <- ctx$config$protocol
  full <- ctx$config$profile == "full"
  validation <- read_csv(ctx, "metrics", "validation_model_comparison.csv")
  test <- read_csv(ctx, "metrics", "test_model_comparison.csv")
  predictions <- read_csv(ctx, "predictions", "test_predictions.csv")
  strongest <- read_csv(ctx, "metrics", "strongest_baseline_selection.csv")$model[1L]
  models <- intersect(unique(c("SARIMA24", "SARIMAX24", "RandomForest", strongest,
                               if (!full) "ARIMA")), unique(test$model))
  add(plot_score_comparison(validation, "Validation forecast errors"),
      "validation_comparison", "Common validation errors by model and scope", "validation", width = 13, height = 8)
  add(plot_score_comparison(test, "Historical test forecast errors"),
      "test_comparison", "Common historical test errors by model and scope", "test", width = 13, height = 8)
  days <- sort(unique(predictions$forecast_day))
  example <- days[days >= "2018-10-15" & days <= "2018-10-21"]
  if (!length(example)) example <- head(days, 7)
  start <- min(example)
  end <- max(example)
  add(plot_test_window(predictions, models, start, end, p$timezone, "Day-ahead forecasts and observed rentals"),
      "test_typical_week", "Fixed historical comparison window", "test", width = 12)
  closures <- plot_test_window(predictions, models, "2018-11-02", "2018-11-10",
                               p$timezone, "Forecast behavior around service closures")
  if (!is.null(closures)) add(closures, "test_closures", "Errors around historical closures", "test", width = 12)

  interval_models <- intersect(if (full) c("SARIMA24", "DHR_ARIMA", "SARIMAX24") else "ARIMA",
                               unique(predictions$model))
  for (name in interval_models) {
    z <- predictions[predictions$model == name & predictions$forecast_day >= start & predictions$forecast_day <= end, ]
    z$timestamp <- as.POSIXct(z$timestamp, tz = p$timezone)
    stem <- switch(name, SARIMA24 = "sarima", DHR_ARIMA = "dhr", SARIMAX24 = "sarimax", ARIMA = "arima")
    add(ggplot2::ggplot(z, ggplot2::aes(timestamp)) +
          ggplot2::geom_ribbon(ggplot2::aes(ymin = lo95, ymax = hi95), fill = "#BDD9E8", alpha = .5) +
          ggplot2::geom_ribbon(ggplot2::aes(ymin = lo80, ymax = hi80), fill = "#7AB3CD", alpha = .5) +
          ggplot2::geom_line(ggplot2::aes(y = actual), colour = "#172B3A", linewidth = .55) +
          ggplot2::geom_line(ggplot2::aes(y = prediction), colour = model_palette[name], linewidth = .65) +
          ggplot2::labs(title = paste(name, "day-ahead prediction intervals"),
                        subtitle = "Nominal 80% and 95% bands; coverage assessed on the entire test period",
                        x = "Time", y = "Rentals per hour"),
        paste0(stem, "_prediction_intervals"), paste(name, "prediction intervals"), "test", width = 12)
  }

  horizon <- read_csv(ctx, "metrics", "test_errors_by_horizon.csv")
  horizon$group <- as.integer(horizon$group)
  add(ggplot2::ggplot(horizon[horizon$model %in% models, ], ggplot2::aes(group, RMSE, colour = model)) +
        ggplot2::geom_line(linewidth = .8) + ggplot2::scale_colour_manual(values = model_palette) +
        ggplot2::scale_x_continuous(breaks = c(1, 4, 8, 12, 16, 20, 24)) +
        ggplot2::labs(title = "Historical test error by forecast horizon",
                      subtitle = "h = 1 is midnight; h = 24 is 23:00 of the target day",
                      x = "Forecast horizon (hours)", y = "RMSE (rentals/hour)"),
      "errors_by_horizon", "Test RMSE by forecast horizon", "test")
  day <- read_csv(ctx, "metrics", "test_errors_by_day_type.csv")
  add(ggplot2::ggplot(day, ggplot2::aes(model, RMSE, fill = model)) +
        ggplot2::geom_col(show.legend = FALSE) + ggplot2::scale_fill_manual(values = model_palette) +
        ggplot2::facet_wrap(~ group) + ggplot2::labs(title = "Test error by day type", x = "Model", y = "RMSE (rentals/hour)") +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 35, hjust = 1)),
      "errors_by_day_type", "Weekday and weekend test RMSE", "test", width = 12)

  res <- read_csv(ctx, "diagnostics", "selected_model_residuals.csv")
  res$timestamp <- as.POSIXct(res$timestamp, tz = p$timezone)
  add(ggplot2::ggplot(res, ggplot2::aes(timestamp, residual)) +
        ggplot2::geom_line(linewidth = .3, colour = "#247BA0") + ggplot2::facet_grid(model ~ ., scales = "free_y") +
        ggplot2::labs(title = "Pre-test fitted-model residuals",
                      subtitle = paste("History available through", p$test_start - 1L),
                      x = "Time", y = "Residual on fitted scale"),
      "selected_residual_series", "Residuals before the test period", "diagnostics", height = 8)
  ra <- do.call(rbind, lapply(split(res, res$model), function(g) {
    data.frame(model = g$model[1], lag = 1:336,
               acf = as.numeric(acf(g$residual, lag.max = 336, plot = FALSE)$acf)[-1L],
               bound = 1.96 / sqrt(nrow(g)))
  }))
  add(ggplot2::ggplot(ra, ggplot2::aes(lag, acf)) +
        ggplot2::geom_segment(ggplot2::aes(xend = lag, y = 0, yend = acf), colour = "#247BA0", linewidth = .3) +
        ggplot2::geom_line(ggplot2::aes(y = bound), linetype = 2, colour = "#D75D43") +
        ggplot2::geom_line(ggplot2::aes(y = -bound), linetype = 2, colour = "#D75D43") +
        ggplot2::facet_grid(model ~ .) + ggplot2::labs(title = "Residual autocorrelation",
                                                     x = "Lag (hours)", y = "ACF"),
      "selected_residual_acf", "Pre-test residual autocorrelation", "diagnostics", height = 8)
  add(ggplot2::ggplot(res, ggplot2::aes(sample = residual)) +
        ggplot2::stat_qq(size = .5, alpha = .35, colour = "#247BA0") +
        ggplot2::stat_qq_line(colour = "#D75D43") + ggplot2::facet_wrap(~ model, scales = "free", ncol = 2) +
        ggplot2::labs(title = "Residual normal Q-Q plots", subtitle = "Normality and serial independence are distinct assumptions",
                      x = "Theoretical quantile", y = "Residual quantile"),
      "selected_residual_qq", "Pre-test residual normality diagnostics", "diagnostics", width = 12)

  cv <- read_csv(ctx, "metrics", "prediction_interval_coverage.csv")
  cv <- cv[cv$subset == "all", ]
  cv$level_label <- paste0(cv$level, "% nominal interval")
  add(ggplot2::ggplot(cv, ggplot2::aes(model, coverage, fill = model)) +
        ggplot2::geom_col(show.legend = FALSE) +
        ggplot2::geom_hline(data = unique(cv[, c("level_label", "level")]),
                            ggplot2::aes(yintercept = level / 100), linetype = 2) +
        ggplot2::scale_fill_manual(values = model_palette) + ggplot2::facet_wrap(~ level_label) +
        ggplot2::scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
        ggplot2::labs(title = "Empirical prediction interval coverage", subtitle = "All test hours; dashed lines mark nominal coverage",
                      x = "Model", y = "Coverage"),
      "interval_coverage", "Historical test interval calibration", "test")
  imp <- head(read_csv(ctx, "diagnostics", "rf_training_feature_importance.csv"), 15)
  add(ggplot2::ggplot(imp, ggplot2::aes(reorder(feature, impurity_importance), impurity_importance)) +
        ggplot2::geom_col(fill = model_palette["RandomForest"]) + ggplot2::coord_flip() +
        ggplot2::labs(title = "Random forest feature importance", subtitle = "Pre-test model; impurity importance is not causal evidence",
                      x = "Feature", y = "Normalized impurity importance"),
      "rf_feature_importance", "Top 15 random forest features", "diagnostics", height = 7)
  future <- read_csv(ctx, "predictions", "future_24h_forecasts.csv")
  future$timestamp <- as.POSIXct(future$timestamp, tz = p$timezone)
  add(ggplot2::ggplot(future, ggplot2::aes(timestamp, prediction, colour = model)) +
        ggplot2::geom_line(linewidth = .85) + ggplot2::scale_colour_manual(values = model_palette) +
        ggplot2::labs(title = "24-hour forecast beyond the historical snapshot",
                      subtitle = "December 1, 2018; no observed target values or future measured weather",
                      x = "Seoul local time", y = "Forecast rentals per hour"),
      "future_24h", "Day-ahead historical extrapolation", "forecast")
  daily <- read_csv(ctx, "metrics", "test_daily_errors.csv")
  daily$date <- as.Date(daily$date)
  add(ggplot2::ggplot(daily[daily$model %in% models, ], ggplot2::aes(date, RMSE, colour = model)) +
        ggplot2::geom_line(linewidth = .6) + ggplot2::scale_colour_manual(values = model_palette) +
        ggplot2::labs(title = "Daily historical test errors", subtitle = "Each daily score covers 24 forecast hours",
                      x = "Forecast date", y = "Daily RMSE (rentals/hour)"),
      "daily_test_errors", "Daily test RMSE", "test", width = 12)
  wc <- read_csv(ctx, "diagnostics", "arima_validation_weekday_coverage.csv")
  wc <- aggregate(forecast_days ~ family + weekday, wc, mean)
  add(ggplot2::ggplot(wc, ggplot2::aes(factor(weekday), forecast_days, fill = family)) +
        ggplot2::geom_col(position = "dodge") + ggplot2::scale_fill_manual(values = model_palette) +
        ggplot2::labs(title = "Validation coverage by weekday", subtitle = "Completed candidates only; weekly scheduled refits",
                      x = "Weekday (1 = Monday)", y = "Mean forecast days per candidate"),
      "validation_weekday_coverage", "Coverage of completed ARIMA candidates", "validation")
  base <- test[test$model %in% c(baseline_ids, "SARIMA24", "SARIMAX24", "RandomForest") & test$subset == "all", ]
  add(ggplot2::ggplot(base, ggplot2::aes(reorder(model, RMSE), RMSE, fill = model)) +
        ggplot2::geom_col(show.legend = FALSE) + ggplot2::coord_flip() + ggplot2::scale_fill_manual(values = model_palette) +
        ggplot2::labs(title = "Selected models and transparent baselines",
                      subtitle = paste("Validation-selected reference:", strongest, "| Historical test"),
                      x = "Model", y = "RMSE (rentals/hour)"),
      "stronger_baselines", "Historical test performance against baselines", "test", height = 7)
  if (full) {
    structure <- read_csv(ctx, "diagnostics", "residual_structure_comparison.csv")
    add(ggplot2::ggplot(structure, ggplot2::aes(factor(lag), acf, fill = model)) +
          ggplot2::geom_col(position = "dodge") +
          ggplot2::scale_fill_manual(values = c(model_palette, SARIMA24_v1 = "#88949E")) +
          ggplot2::labs(title = "Residual autocorrelation across benchmark versions",
                        subtitle = "Selected training residuals; sample windows can differ",
                        x = "Lag (hours)", y = "Residual ACF"),
        "residual_structure_comparison", "Residual structure compared with v1", "diagnostics")
  }
}

build_plots <- function(ctx) {
  old_theme <- ggplot2::theme_set(plot_theme())
  on.exit(ggplot2::theme_set(old_theme), add = TRUE)
  rows <- list()
  add <- function(p, name, caption, group, width = 10, height = 5.8) {
    rows[[length(rows) + 1L]] <<- save_plot(ctx, p, name, caption, group, width, height)
  }
  data <- read_hourly(ctx)
  plot_data_overview(ctx, data, add)
  plot_stationarity(ctx, data, add)
  plot_evaluation(ctx, data, add)
  manifest <- do.call(rbind, rows)
  write_csv(ctx, "plots", "plot_manifest.csv", manifest)
  manifest
}
