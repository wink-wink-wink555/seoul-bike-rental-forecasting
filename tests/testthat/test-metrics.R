test_that("point scores agree with their definitions including zero targets", {
  actual <- c(0, 5, 10)
  predicted <- c(0, 4, 12)
  score <- metrics(actual, predicted, 2)
  expect_equal(unname(score["n"]), 3)
  expect_equal(unname(score["MAE"]), 1)
  expect_equal(unname(score["RMSE"]), sqrt(5 / 3))
  expect_equal(unname(score["sMAPE"]), (200 / 9 + 400 / 22) / 3)
  expect_equal(unname(score["MASE168"]), .5)
  expect_equal(unname(score["bias"]), 1 / 3)
  expect_equal(scale_at(1:200, 199L), 168)
  expect_error(metrics(actual, predicted, 0))
})

test_that("prediction intervals calculate empirical rather than nominal coverage", {
  pred <- data.frame(model = "ARIMA", actual = c(1, 5), operating = 1L,
                     lo80 = c(0, 0), hi80 = c(2, 2), lo95 = c(0, 0), hi95 = c(4, 4))
  result <- interval_scores(pred)
  row <- result[result$subset == "all" & result$level == 80, ]
  expect_equal(row$coverage, .5)
  expect_equal(row$mean_width, 2)
  expect_equal(row$winkler_score, 17)
})

test_that("selection ignores retrospective operating-only scores and breaks ties by MAE", {
  scores <- data.frame(candidate = c("a", "b", "c"), subset = c("all", "operating", "all"),
                       RMSE = c(4, 1, 4), MAE = c(3, 1, 2))
  expect_equal(best_candidate(scores), "c")
})
