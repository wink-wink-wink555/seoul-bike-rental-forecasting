fetch_source <- function(ctx, allow_download = FALSE) {
  path <- raw_file(ctx)
  archive <- raw_file(ctx, "seoul_bike_sharing_demand.zip")
  if (!file.exists(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (!file.exists(archive)) {
      if (!allow_download) {
        stop("No local source archive. Run scripts/fetch_data.R --download to recover it.",
             call. = FALSE)
      }
      metadata <- jsonlite::read_json(raw_file(ctx, "source_metadata.json"))
      utils::download.file(metadata$download_url, archive, mode = "wb")
    }
    utils::unzip(archive, files = "SeoulBikeData.csv", exdir = dirname(path))
  }
  verify_source(path)
  invisible(path)
}

prepare_data <- function(ctx) {
  path <- fetch_source(ctx)
  raw <- utils::read.csv(path, fileEncoding = "latin1", check.names = FALSE)
  stopifnot(ncol(raw) == 14L, nrow(raw) == 8760L)
  source_names <- names(raw)
  names(raw) <- c("date", "count", "hour", "temperature", "humidity", "wind_speed",
                  "visibility", "dew_point", "solar_radiation", "rainfall", "snowfall",
                  "season", "holiday", "functioning_day")
  p <- ctx$config$protocol
  d <- raw
  d$date <- as.Date(d$date, "%d/%m/%Y")
  d$timestamp <- as.POSIXct(paste(d$date, sprintf("%02d:00:00", d$hour)), tz = p$timezone)
  d <- d[order(d$timestamp), ]
  d$index <- seq_len(nrow(d))
  d$operating <- as.integer(d$functioning_day == "Yes")
  d$holiday_flag <- as.integer(d$holiday == "Holiday")
  d$weekday <- as.integer(format(d$date, "%u"))
  d$weekend <- as.integer(d$weekday >= 6L)
  d$month <- format(d$date, "%Y-%m")
  d$split <- ifelse(d$date <= p$initial_end, "initial_training",
                    ifelse(d$date <= p$validation_end, "validation", "test"))
  validate_hourly(d)
  export <- d
  export$timestamp <- format(d$timestamp, "%Y-%m-%d %H:%M:%S", tz = p$timezone)
  write_csv(ctx, "data", "seoul_hourly.csv", export)

  units <- c("date", "rentals/hour", "hour of day", "degrees C", "%", "m/s", "10 m",
             "degrees C", "MJ/m2", "mm", "cm", "category", "category", "category")
  write_csv(ctx, "data", "variable_dictionary.csv", data.frame(
    original_name = source_names, clean_name = names(raw), unit = units,
    role = c("time", "target", "calendar", rep("observed_weather", 8), "calendar",
             "calendar", "retrospective_operating_status")))
  write_csv(ctx, "data", "data_quality.csv", data.frame(
    check = c("rows", "columns_raw", "missing_cells", "duplicate_timestamps", "non_hourly_steps",
              "zeros", "non_operating_hours", "operating_zeros", "raw_md5"),
    value = c(nrow(d), ncol(raw), sum(is.na(d)), sum(duplicated(d$timestamp)),
              sum(diff(as.numeric(d$timestamp)) != 3600), sum(d$count == 0),
              sum(d$operating == 0), sum(d$count == 0 & d$operating == 1), unname(tools::md5sum(path)))))
  closed <- which(d$operating == 0)
  groups <- split(closed, cumsum(c(TRUE, diff(closed) != 1)))
  write_csv(ctx, "data", "closure_intervals.csv", do.call(rbind, lapply(groups, function(i) {
    data.frame(start = d$timestamp[min(i)], end = d$timestamp[max(i)], hours = length(i))
  })))
  splits <- do.call(rbind, lapply(split(d, d$split), function(g) {
    data.frame(split = g$split[1], start = min(g$timestamp), end = max(g$timestamp),
               n = nrow(g), days = length(unique(g$date)), closure_hours = sum(g$operating == 0),
               closure_percent = 100 * mean(g$operating == 0))
  }))
  write_csv(ctx, "data", "split_information.csv", splits)
  daily <- do.call(rbind, lapply(split(d, d$date), function(g) {
    data.frame(date = g$date[1], rentals = sum(g$count), operating_hours = sum(g$operating),
               temperature = mean(g$temperature), rainfall = sum(g$rainfall), split = g$split[1])
  }))
  write_csv(ctx, "data", "seoul_daily.csv", daily)
  message("Validated ", nrow(d), " consecutive hours; 295 structural zero records retained.")
  invisible(d)
}
