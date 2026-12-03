baseline_ids <- c("Naive24", "Naive168", "Mean7", "Median7", "DayTypeMean28")

baseline_predictions <- function(data, days, protocol) {
  predictions <- list()
  audits <- list()
  counter <- 0L
  for (j in seq_along(days)) {
    day <- days[j]
    origin <- forecast_origin(data, day)
    targets <- origin + seq_len(protocol$horizon)
    for (id in baseline_ids) {
      sources <- lapply(targets, function(target) {
        if (id == "Naive24") return(target - 24L)
        if (id == "Naive168") return(target - 168L)
        if (id %in% c("Mean7", "Median7")) return(target - 24L * (1:7))
        ii <- target - 24L * (1:28)
        ii[data$weekend[ii] == data$weekend[target]]
      })
      stopifnot(all(vapply(sources, function(ii) {
        length(ii) > 0L && min(ii) >= 1L && max(ii) <= origin
      }, logical(1))))
      pp <- vapply(sources, function(ii) {
        if (id == "Median7") median(data$count[ii]) else mean(data$count[ii])
      }, numeric(1))
      counter <- counter + 1L
      predictions[[counter]] <- data.frame(
        model = id, candidate = id, index = targets, origin_index = origin,
        horizon = seq_len(protocol$horizon), forecast_day = as.character(day),
        timestamp = format(data$timestamp[targets], "%Y-%m-%d %H:%M:%S", tz = protocol$timezone),
        actual = data$count[targets], operating = data$operating[targets], prediction = pp)
      audits[[counter]] <- data.frame(
        model = id, index = targets, origin_index = origin,
        min_source_index = vapply(sources, min, integer(1)),
        max_source_index = vapply(sources, max, integer(1)),
        history_n = vapply(sources, length, integer(1)))
    }
  }
  out <- do.call(rbind, predictions)
  attr(out, "audit") <- do.call(rbind, audits)
  out
}
