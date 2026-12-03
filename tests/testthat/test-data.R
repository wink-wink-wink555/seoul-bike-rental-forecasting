test_that("the frozen dataset preserves every hourly observation", {
  ctx <- test_context()
  d <- test_data()
  expect_identical(verify_source(raw_file(ctx)), official_md5)
  expect_equal(nrow(d), 8760L)
  expect_equal(sum(d$count == 0), 295L)
  expect_true(all((d$count == 0) == (d$operating == 0)))
  expect_true(all(diff(as.numeric(d$timestamp)) == 3600))
  expect_equal(as.integer(table(factor(d$split,
    levels = c("initial_training", "validation", "test")))), c(5832L, 1464L, 1464L))
  expect_equal(min(d$date), as.Date("2017-12-01"))
  expect_equal(max(d$date), as.Date("2018-11-30"))
})

test_that("checksum mismatch is rejected", {
  path <- tempfile(fileext = ".csv")
  writeLines("not the source snapshot", path)
  expect_error(verify_source(path), "checksum")
})

test_that("forecast origins are aligned to the previous day", {
  d <- test_data()
  origin <- forecast_origin(d, as.Date("2018-10-01"))
  expect_equal(origin, 7296L)
  expect_equal(d$hour[origin], 23)
  expect_equal(d$date[origin], as.Date("2018-09-30"))
  expect_equal(d$hour[origin + 1:24], 0:23)
  expect_error(forecast_origin(d, as.Date("2018-12-03")), "preceding")
})
