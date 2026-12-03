# Contributing

## Setup

```sh
Rscript --vanilla scripts/bootstrap.R
Rscript scripts/run_tests.R
Rscript scripts/run_pipeline.R --profile=smoke --run-id=dev-smoke --no-cache
```

Keep changes focused. Prefer clear functions, explicit data and configuration parameters, two-space indentation and meaningful names. Do not add new dependencies when the existing R toolchain can reasonably do the job.

When changing a forecasting or feature function, add a test that covers its information boundary and output contract. Changes to model candidates or evaluation rules must be made in configuration and documented.

Do not tune models against the previously inspected historical test. Preserve the frozen benchmark and official source files; use a new run ID for changes that affect forecasts. Generated artifacts, package libraries and caches remain ignored.

Before submitting changes, run the unit tests and smoke pipeline, verify affected results, and update the relevant technical documentation.
