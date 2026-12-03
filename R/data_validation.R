official_md5 <- "bf632307dcb419f67df589faaa0318e1"

verify_source <- function(path) {
  if (!file.exists(path)) stop("Official source CSV is missing: ", path, call. = FALSE)
  hash <- tolower(unname(tools::md5sum(path)))
  if (!identical(hash, official_md5)) {
    stop("The official source checksum does not match the frozen snapshot.", call. = FALSE)
  }
  invisible(hash)
}

validate_hourly <- function(d) {
  stopifnot(nrow(d) == 8760L, !anyNA(d), !anyDuplicated(d$timestamp),
            all(diff(as.numeric(d$timestamp)) == 3600),
            identical(as.integer(d$index), seq_len(nrow(d))),
            all(d$count >= 0), all(d$count == floor(d$count)), all(d$hour %in% 0:23),
            all(d$operating %in% 0:1), all(d$count[d$operating == 0] == 0),
            sum(d$count == 0) == 295L, all(d$count[d$operating == 1] > 0),
            min(d$date) == as.Date("2017-12-01"), max(d$date) == as.Date("2018-11-30"))
  invisible(d)
}

read_hourly <- function(ctx) {
  d <- read_csv(ctx, "data", "seoul_hourly.csv")
  timezone <- ctx$config$protocol$timezone
  times <- as.POSIXct(paste(d$date, sprintf("%02d:00:00", d$hour)),
                      format = "%Y-%m-%d %H:%M:%S", tz = timezone)
  if (!identical(d$timestamp, format(times, "%Y-%m-%d %H:%M:%S", tz = timezone))) {
    stop("Stored timestamps do not match the date and hour fields.", call. = FALSE)
  }
  d$timestamp <- times
  d$date <- as.Date(d$date)
  validate_hourly(d)
  d
}

forecast_origin <- function(data, day) {
  day <- as.Date(day)
  if (length(day) != 1L || is.na(day)) stop("Invalid forecast date")
  before <- which(data$date < day)
  if (!length(before)) stop("No history for forecast date ", day)
  origin <- tail(before, 1L)
  if (data$date[origin] != day - 1L || data$hour[origin] != 23L) {
    stop("Forecast origin must be the preceding day's final observation")
  }
  as.integer(origin)
}
