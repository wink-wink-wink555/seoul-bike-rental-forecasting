training_series <- function(data, protocol) {
  y <- data$count[data$date <= protocol$initial_end]
  list(raw = y, log1p = log1p(y), diff1 = diff(log1p(y)),
       diff24 = diff(log1p(y), lag = 24), diff1_diff24 = diff(diff(log1p(y), lag = 24)))
}

stationarity_table <- function(series, fixed = FALSE) {
  do.call(rbind, lapply(names(series), function(name) {
    v <- series[[name]]
    trend <- name %in% c("raw", "log1p")
    max_lag <- if (fixed) 168L else 48L
    adf <- urca::ur.df(v, type = if (trend) "trend" else "drift", lags = max_lag,
                       selectlags = if (fixed) "Fixed" else "BIC")
    kp <- if (fixed) {
      urca::ur.kpss(v, type = if (trend) "tau" else "mu", use.lag = 168)
    } else {
      urca::ur.kpss(v, type = if (trend) "tau" else "mu", lags = "long")
    }
    data.frame(
      series = name, n = length(v), adf_deterministic = if (trend) "trend" else "drift",
      adf_max_lag = max_lag,
      adf_selected_lag = if (fixed) 168 else sum(grepl("^z.diff.lag", rownames(adf@testreg$coefficients))),
      adf_statistic = adf@teststat[1, 1], adf_cv_5pct = adf@cval[1, "5pct"],
      adf_reject_unit_root_5pct = adf@teststat[1, 1] < adf@cval[1, "5pct"],
      kpss_statistic = kp@teststat[1], kpss_cv_5pct = kp@cval[1, "5pct"],
      kpss_reject_stationarity_5pct = kp@teststat[1] > kp@cval[1, "5pct"])
  }))
}

acf_pacf <- function(v, name, maxlag = 336L) {
  a <- as.numeric(acf(as.numeric(v), lag.max = maxlag, plot = FALSE)$acf)[-1L]
  p <- as.numeric(pacf(as.numeric(v), lag.max = maxlag, plot = FALSE)$acf)
  stopifnot(length(a) == maxlag, length(p) == maxlag, abs(a[1] - p[1]) < 1e-10)
  rbind(data.frame(series = name, lag = seq_len(maxlag), value = a, function_type = "ACF"),
        data.frame(series = name, lag = seq_len(maxlag), value = p, function_type = "PACF"))
}

run_diagnostics <- function(ctx) {
  d <- read_hourly(ctx)
  p <- ctx$config$protocol
  train <- d[d$date <= p$initial_end, ]
  op <- train[train$operating == 1, ]

  desc <- do.call(rbind, lapply(c("all", "operating", "initial_training"), function(subset) {
    z <- switch(subset, all = d$count, operating = d$count[d$operating == 1],
                initial_training = train$count)
    data.frame(subset = subset, n = length(z), mean = mean(z), sd = sd(z), min = min(z),
               q1 = unname(quantile(z, .25)), median = median(z), q3 = unname(quantile(z, .75)),
               max = max(z))
  }))
  write_csv(ctx, "diagnostics", "descriptive_statistics.csv", desc)
  op$day_type <- ifelse(op$weekend == 1, "weekend", "weekday")
  write_csv(ctx, "diagnostics", "hourly_profile_training.csv", aggregate(count ~ hour + day_type, op, mean))
  monthly <- do.call(rbind, lapply(split(d, d$month), function(g) {
    data.frame(month = g$month[1], n = nrow(g), mean = mean(g$count),
               operating_mean = mean(g$count[g$operating == 1]), total = sum(g$count),
               closure_hours = sum(g$operating == 0))
  }))
  write_csv(ctx, "diagnostics", "monthly_summary.csv", monthly)
  weather <- do.call(rbind, lapply(c("temperature", "humidity", "wind_speed", "rainfall", "snowfall"),
                                  function(v) {
    data.frame(variable = v, pearson = cor(op[[v]], op$count), spearman = cor(op[[v]], op$count, method = "spearman"))
  }))
  write_csv(ctx, "diagnostics", "weather_correlations_training.csv", weather)
  mt <- forecast::mstl(forecast::msts(log1p(train$count), seasonal.periods = c(24, 168)), robust = TRUE)
  cmp <- as.data.frame(mt)
  cmp$timestamp <- train$timestamp
  write_csv(ctx, "diagnostics", "mstl_training_components.csv", cmp)

  series <- training_series(d, p)
  write_csv(ctx, "diagnostics", "stationarity_tests.csv", stationarity_table(series))
  write_csv(ctx, "diagnostics", "stationarity_sensitivity.csv", stationarity_table(series, fixed = TRUE))
  write_csv(ctx, "diagnostics", "differencing_recommendations.csv",
            data.frame(method = c("ndiffs_KPSS_log1p", "nsdiffs_seasonal_strength_log1p"),
                       recommendation = c(forecast::ndiffs(series$log1p, test = "kpss", max.d = 1),
                                          forecast::nsdiffs(ts(series$log1p, frequency = 24), test = "seas", max.D = 1))))
  corr <- do.call(rbind, lapply(c("log1p", "diff24", "diff1_diff24"), function(name) {
    acf_pacf(series[[name]], name)
  }))
  write_csv(ctx, "diagnostics", "acf_pacf_training.csv", corr)
  invisible(NULL)
}
