metrics <- function(actual, predicted, scale) {
  stopifnot(length(actual) == length(predicted), length(actual) > 0L,
            all(is.finite(actual)), all(is.finite(predicted)), is.finite(scale), scale > 0)
  e <- actual - predicted
  den <- abs(actual) + abs(predicted)
  c(n = length(e), MAE = mean(abs(e)), RMSE = sqrt(mean(e^2)),
    sMAPE = mean(ifelse(den == 0, 0, 200 * abs(e) / den)),
    MASE168 = mean(abs(e)) / scale, bias = mean(predicted - actual))
}

scale_at <- function(y, end, lag = 168L) {
  stopifnot(end > lag, end <= length(y))
  mean(abs(y[(lag + 1L):end] - y[seq_len(end - lag)]))
}

score_predictions <- function(pred, scale) {
  do.call(rbind, lapply(split(pred, pred$model), function(g) {
    do.call(rbind, lapply(c("all", "operating"), function(subset) {
      z <- if (subset == "all") g else g[g$operating == 1, ]
      if (!nrow(z)) return(NULL)
      data.frame(model = g$model[1], subset = subset,
                 as.list(metrics(z$actual, z$prediction, scale)), row.names = NULL)
    }))
  }))
}

group_score <- function(pred, group, scale) {
  pred$group <- group
  do.call(rbind, lapply(split(pred, list(pred$model, pred$group), drop = TRUE), function(g) {
    data.frame(model = g$model[1], group = g$group[1],
               as.list(metrics(g$actual, g$prediction, scale)), row.names = NULL)
  }))
}

prediction_columns <- c("model", "candidate", "index", "origin_index", "horizon",
                        "forecast_day", "timestamp", "actual", "operating", "prediction",
                        "lo80", "hi80", "lo95", "hi95")

align_predictions <- function(x) {
  for (name in setdiff(prediction_columns, names(x))) x[[name]] <- NA_real_
  x[, prediction_columns]
}

interval_scores <- function(pred) {
  available <- pred[!is.na(pred$lo80), ]
  do.call(rbind, lapply(split(available, available$model), function(g) {
    do.call(rbind, lapply(c("all", "operating"), function(subset) {
      z <- if (subset == "all") g else g[g$operating == 1, ]
      if (!nrow(z)) return(NULL)
      do.call(rbind, lapply(c(80, 95), function(level) {
        low <- z[[paste0("lo", level)]]
        high <- z[[paste0("hi", level)]]
        alpha <- 1 - level / 100
        covered <- z$actual >= low & z$actual <= high
        winkler <- high - low + 2 / alpha * (low - z$actual) * (z$actual < low) +
          2 / alpha * (z$actual - high) * (z$actual > high)
        data.frame(model = g$model[1], subset = subset, level = level, n = nrow(z),
                   covered_n = sum(covered), coverage = mean(covered),
                   mean_width = mean(high - low), winkler_score = mean(winkler))
      }))
    }))
  }))
}
