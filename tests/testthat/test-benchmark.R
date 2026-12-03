test_that("versioned benchmark covers the same hours for all ten methods", {
  path <- file.path(project_root, "benchmarks", "historical_v2")
  validation <- utils::read.csv(file.path(path, "validation_model_comparison.csv"))
  test <- utils::read.csv(file.path(path, "test_model_comparison.csv"))
  v <- validation[validation$subset == "all", ]
  t <- test[test$subset == "all", ]
  expect_equal(nrow(v), 10L)
  expect_equal(nrow(t), 10L)
  expect_true(all(v$n == 1464L & t$n == 1464L))
  expect_equal(t$model[which.min(t$RMSE)], "RandomForest")
  expect_equal(t$RMSE[t$model == "RandomForest"], 443.390424203713, tolerance = 1e-10)
  base <- v[v$model %in% baseline_ids, ]
  expect_equal(base$model[which.min(base$RMSE)], "DayTypeMean28")
})

test_that("benchmark presentation pairs all-hours and operating-hours metrics by model", {
  scores <- utils::read.csv(file.path(project_root, "benchmarks", "historical_v2", "test_model_comparison.csv"))
  table <- paired_scope_table(scores[rev(seq_len(nrow(scores))), ], "model", c("n", "RMSE", "MAE"), "RMSE")
  expect_equal(nrow(table), 10L)
  expect_true(all(table[["All-hours n"]] == 1464L))
  expect_true(all(table[["Operating-hours n"]] == 1313L))
  for (scope in c("all", "operating")) {
    reference <- scores[scores$subset == scope, ]
    prefix <- if (scope == "all") "All-hours" else "Operating-hours"
    at <- match(table$model, reference$model)
    expect_equal(table[[paste(prefix, "RMSE")]], reference$RMSE[at])
    expect_equal(table[[paste(prefix, "MAE")]], reference$MAE[at])
  }
  expect_equal(table$model[1], "RandomForest")
  expect_equal(table$model[which.min(table[["Operating-hours RMSE"]])], "DayTypeMean28")
  missing <- paired_scope_table(scores[scores$subset == "all", ], "model", c("n", "RMSE"), "RMSE")
  expect_true(all(is.na(missing[["Operating-hours RMSE"]])))
  intervals <- utils::read.csv(file.path(project_root, "benchmarks", "historical_v2", "prediction_interval_coverage.csv"))
  paired <- paired_scope_table(intervals, c("model", "level"), "coverage")
  reference <- intervals[intervals$subset == "operating", ]
  at <- match(paste(paired$model, paired$level), paste(reference$model, reference$level))
  expect_equal(nrow(paired), 8L)
  expect_equal(paired[["Operating-hours coverage"]], reference$coverage[at])
})

test_that("source files parse and maintained project names are English", {
  directories <- file.path(project_root, c("R", "scripts", "config", "tests", "docs", "benchmarks"))
  files <- unlist(lapply(directories, list.files, recursive = TRUE, full.names = TRUE))
  text_files <- files[grepl("\\.(R|json|md|ps1|csv|yml)$", files)]
  has_han <- function(x) {
    any(vapply(enc2utf8(x), function(value) {
      code <- utf8ToInt(value)
      anyNA(code) || any((code >= 0x3400 & code <= 0x9FFF) |
                          (code >= 0xF900 & code <= 0xFAFF))
    }, logical(1)))
  }
  expect_false(has_han(substring(files, nchar(project_root) + 2L)))
  for (file in text_files) {
    contents <- readLines(file, encoding = "UTF-8", warn = FALSE)
    expect_false(has_han(contents), info = file)
    if (grepl("\\.R$", file)) expect_true(is.expression(parse(file, encoding = "UTF-8")), info = file)
  }
})

test_that("targeted fresh-fit regression preserved every selected family", {
  x <- utils::read.csv(file.path(project_root, "benchmarks", "historical_v2", "first_day_regression.csv"))
  expect_equal(nrow(x), 5L)
  expect_true(all(x$forecast_points == 24L))
  expect_true(all(x$passed))
  expect_true(all(x$max_abs_difference < 1e-7))
})
