test_that("random forest features are invariant to target-day observations", {
  ctx <- test_context()
  d <- test_data()
  day <- as.Date("2018-10-01")
  origin <- forecast_origin(d, day)
  original <- rf_features(d, day, ctx$config$protocol)
  changed <- d
  targets <- origin + 1:24
  cols <- c("count", "temperature", "humidity", "rainfall", "wind_speed", "solar_radiation", "operating")
  changed[targets, cols] <- changed[targets, cols] + 10000
  feature <- rf_features(changed, day, ctx$config$protocol)
  inputs <- setdiff(names(original), c("actual", "operating"))
  expect_equal(feature[, inputs], original[, inputs])
  expect_true(all(feature$max_source_index <= feature$origin_index))
  expect_false(identical(feature$actual, original$actual))
})

test_that("calendar regression uses lagged rather than target-day weather", {
  cfg <- load_config(file.path(project_root, "config"))
  d <- test_data()
  origin <- forecast_origin(d, as.Date("2018-10-01"))
  indices <- origin + 1:24
  spec <- cfg$arima[["D_raw_K5_weather_84d"]]
  expected <- design_matrix(d, indices, spec, cfg$protocol)
  d[indices, c("temperature", "humidity", "rainfall")] <-
    d[indices, c("temperature", "humidity", "rainfall")] + 100
  expect_equal(design_matrix(d, indices, spec, cfg$protocol), expected)
  expect_true(all(c("temperature_lag24", "humidity_lag24", "rainfall_lag24") %in% colnames(expected)))
})

test_that("baseline rules use history available at the forecast origin", {
  ctx <- test_context()
  d <- test_data()
  day <- as.Date("2018-10-01")
  out <- baseline_predictions(d, day, ctx$config$protocol)
  audit <- attr(out, "audit")
  expect_equal(nrow(out), 5L * 24L)
  expect_true(all(audit$max_source_index <= audit$origin_index))
  expect_true(all(audit$min_source_index >= 1L))
  q <- out[out$model == "Naive168", ]
  expect_equal(q$prediction, d$count[q$index - 168L])
  q <- out[out$model == "Mean7", ]
  expect_equal(q$prediction, vapply(q$index, function(i) mean(d$count[i - 24L * 1:7]), numeric(1)))
})

test_that("weekly refit and training windows use the stated boundaries", {
  cfg <- load_config(file.path(project_root, "config"))
  expect_true(refit_required(as.Date("2018-10-02"), NULL, cfg$protocol))
  expect_true(refit_required(as.Date("2018-10-01"), list(), cfg$protocol))
  expect_false(refit_required(as.Date("2018-10-02"), list(), cfg$protocol))
  spec <- cfg$arima[["A_raw_312_84d"]]
  expect_equal(length(training_indices(7296L, spec)), 84L * 24L)
  expect_equal(tail(training_indices(7296L, spec), 1), 7296L)
})
