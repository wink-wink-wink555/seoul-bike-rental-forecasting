test_that("run context isolates data and rejects invalid IDs", {
  root <- tempfile("artifacts-")
  a <- new_run_context(project_root, "run-a", artifacts_root = root)
  b <- new_run_context(project_root, "run-b", artifacts_root = root)
  expect_false(identical(a$run_dir, b$run_dir))
  expect_error(new_run_context(project_root, "../bad", artifacts_root = root), "Invalid run identifier")
  expect_error(read_csv(a, "metrics", "missing.csv"), "Required artifact is missing")
  write_csv(a, "metrics", "example.csv", data.frame(value = c(1, 2)))
  expect_equal(read_csv(a, "metrics", "example.csv")$value, c(1, 2))
  expect_false(file.exists(artifact_path(b, "metrics", "example.csv")))
})

test_that("stage dependencies are checked against completed or imported work", {
  manifest <- list(stages = list())
  expect_error(validate_stage_request(c("prepare", "evaluate"), manifest), "requires")
  expect_error(validate_stage_request(c("audit", "prepare"), manifest), "ordered")
  expect_no_error(validate_stage_request(pipeline_stages, manifest))
  manifest$stages$prepare <- list(status = "imported")
  expect_no_error(validate_stage_request("validate", manifest))
})

test_that("cache readers reject unreadable artifacts", {
  engine <- list(cache_dir = tempfile("cache-"), cache_enabled = TRUE)
  write_cache(engine, "fit.rds", list(hash = "test", value = 1L))
  expect_equal(read_cache(engine, "fit.rds")$value, 1L)
  writeLines("incomplete", cache_path(engine, "fit.rds"))
  expect_null(read_cache(engine, "fit.rds"))
  engine$cache_enabled <- FALSE
  expect_null(read_cache(engine, "fit.rds"))
})
