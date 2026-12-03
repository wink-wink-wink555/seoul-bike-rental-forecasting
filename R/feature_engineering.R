calendar_for_indices <- function(data, indices, protocol) {
  times <- data$timestamp[1] + (indices - 1L) * 3600
  weekday <- as.integer(format(times, "%u", tz = protocol$timezone))
  data.frame(weekday = weekday, weekend = as.integer(weekday >= 6),
             holiday = vapply(indices, function(i) {
               if (i <= nrow(data)) data$holiday_flag[i] else protocol$forecast_holiday
             }, numeric(1)))
}

fourier_terms <- function(indices, period, k) {
  if (k == 0L) return(NULL)
  z <- do.call(cbind, lapply(seq_len(k), function(i) {
    cbind(sin(2 * pi * i * indices / period), cos(2 * pi * i * indices / period))
  }))
  colnames(z) <- as.vector(rbind(paste0("sin", period, "_", seq_len(k)),
                                paste0("cos", period, "_", seq_len(k))))
  z
}

design_matrix <- function(data, indices, spec, protocol) {
  if (spec$calendar == "none") return(NULL)
  out <- matrix(numeric(), nrow = length(indices), ncol = 0L)
  if (spec$K > 0L) out <- cbind(out, fourier_terms(indices, 24L, spec$K))
  out <- cbind(out, fourier_terms(indices, 168L, spec$weekly_K))
  ca <- calendar_for_indices(data, indices, protocol)
  out <- cbind(out, holiday = ca$holiday)
  if (spec$weekend_interactions) {
    extra <- do.call(cbind, lapply(1:3, function(k) {
      cbind(ca$weekend * sin(2 * pi * k * indices / 24),
            ca$weekend * cos(2 * pi * k * indices / 24))
    }))
    colnames(extra) <- as.vector(rbind(paste0("weekend_sin24_", 1:3), paste0("weekend_cos24_", 1:3)))
    out <- cbind(out, weekend = ca$weekend, extra)
  }
  if (spec$weather) {
    stopifnot(min(indices - 24L) >= 1L, max(indices - 24L) <= nrow(data))
    out <- cbind(out,
                 temperature_lag24 = data$temperature[indices - 24L] / 10,
                 humidity_lag24 = data$humidity[indices - 24L] / 100,
                 rainfall_lag24 = as.numeric(data$rainfall[indices - 24L] > 0))
  }
  out
}

differenced_xreg <- function(x, spec) {
  if (is.null(x)) return(NULL)
  for (j in seq_len(spec$seasonal[2])) {
    x <- x[25:nrow(x), , drop = FALSE] - x[seq_len(nrow(x) - 24L), , drop = FALSE]
  }
  for (j in seq_len(spec$order[2])) {
    x <- x[-1L, , drop = FALSE] - x[-nrow(x), , drop = FALSE]
  }
  x
}

rf_features <- function(data, day, protocol) {
  day <- as.Date(day)
  origin <- forecast_origin(data, day)
  targets <- origin + seq_len(protocol$horizon)
  stopifnot(origin >= 336L, origin <= nrow(data))
  weekday <- as.integer(format(day, "%u"))
  holiday <- if (day <= max(data$date)) {
    data$holiday_flag[match(day, data$date)]
  } else protocol$forecast_holiday
  z <- data.frame(
    index = targets, origin_index = origin, horizon = 1:24, hour = 0:23,
    weekday = weekday, weekend = as.integer(weekday >= 6), holiday = holiday,
    hour_sin = sin(2 * pi * (0:23) / 24), hour_cos = cos(2 * pi * (0:23) / 24))
  for (lag in c(24L, 48L, 168L, 336L)) {
    stopifnot(max(targets - lag) <= origin)
    z[[paste0("count_lag", lag)]] <- data$count[targets - lag]
  }
  z$same_hour_7day_mean <- rowMeans(vapply(1:7, function(k) data$count[targets - 24L * k], numeric(24)))
  for (window in c(24L, 168L)) {
    x <- data$count[(origin - window + 1L):origin]
    z[[paste0("past", window, "_mean")]] <- mean(x)
    z[[paste0("past", window, "_sd")]] <- sqrt(mean((x - mean(x))^2))
  }
  z$last_observed_count <- data$count[origin]
  for (hour in 0:23) z[[sprintf("yesterday_hour_%02d", hour)]] <- data$count[origin - 23L + hour]
  for (col in c("temperature", "humidity", "rainfall", "wind_speed", "solar_radiation")) {
    z[[paste0(col, "_lag24")]] <- data[[col]][targets - 24L]
  }
  z$max_source_index <- origin
  z$forecast_day <- as.character(day)
  z$timestamp <- paste(day, sprintf("%02d:00:00", 0:23))
  z$actual <- data$count[targets]
  z$operating <- data$operating[targets]
  z
}
