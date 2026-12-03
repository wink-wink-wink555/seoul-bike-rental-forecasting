test_that("default configuration preserves the benchmark protocol", {
  cfg <- load_config(file.path(project_root, "config"))
  expect_equal(length(cfg$arima), 28L)
  expect_equal(length(cfg$initial), 19L)
  expect_equal(length(cfg$refinement), 9L)
  expect_equal(length(cfg$random_forest), 7L)
  expect_equal(cfg$protocol$horizon, 24L)
  expect_equal(cfg$protocol$seed, 20261026L)
  expect_equal(cfg$protocol$refit_weekday, 1L)
  expect_equal(cfg$runtime$rf_trees, 400L)
  expect_equal(cfg$protocol$test_start, as.Date("2018-10-01"))
})

test_that("smoke profile is explicit and cheaper than the benchmark", {
  cfg <- load_config(file.path(project_root, "config"), "smoke")
  expect_equal(length(cfg$arima), 1L)
  expect_equal(length(cfg$random_forest), 1L)
  expect_equal(cfg$runtime$arima_workers, 1L)
  expect_equal(cfg$runtime$rf_trees, cfg$runtime$smoke_rf_trees)
  expect_equal(length(phase_days(test_context(), "validation")), cfg$runtime$smoke_days)
  expect_equal(length(phase_days(test_context(), "test")), cfg$runtime$smoke_days)
})

test_that("invalid protocol and runtime values fail before training", {
  cfg <- load_config(file.path(project_root, "config"))
  p <- cfg$protocol
  p$horizon <- 25L
  expect_error(validate_protocol(p), "24-hour horizon")
  p <- cfg$protocol
  p$test_start <- "2018-09-01"
  expect_error(validate_protocol(p), "contiguous")
  r <- cfg$runtime
  r$arima_workers <- 0
  expect_error(validate_runtime(r), "arima_workers")
  expect_error(load_config(file.path(project_root, "config"), "invalid"), "Unknown profile")
})

test_that("candidate schema distinguishes seasonal and ordinary orders", {
  cfg <- load_config(file.path(project_root, "config"))
  row <- spec_to_row(cfg$arima[["S_raw_101_011_full"]])
  expect_false(anyDuplicated(tolower(names(row))) > 0L)
  expect_equal(as.integer(row[1, c("nonseasonal_p", "nonseasonal_d", "nonseasonal_q")]),
               c(1L, 0L, 1L))
  expect_equal(as.integer(row[1, c("seasonal_p", "seasonal_d", "seasonal_q")]),
               c(0L, 1L, 1L))
})
