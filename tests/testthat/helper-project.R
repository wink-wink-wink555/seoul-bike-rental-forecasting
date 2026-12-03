project_root <- Sys.getenv("FORECAST_PROJECT_ROOT")
if (!nzchar(project_root)) stop("Run tests via scripts/run_tests.R")

test_context <- local({
  ctx <- NULL
  function() {
    if (is.null(ctx)) {
      ctx <<- new_run_context(project_root, "unit-checks", "smoke",
                              artifacts_root = tempfile("forecast-tests-"))
      create_run_dirs(ctx)
      prepare_data(ctx)
    }
    ctx
  }
})

test_data <- function() read_hourly(test_context())
