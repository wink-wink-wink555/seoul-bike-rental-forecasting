# Reproducibility

## Environment

The lockfile was generated from the verified R 4.6.1 environment used for the historical data and model artifacts. Core dependencies are forecast 9.0.2, ggplot2 4.0.3, urca 1.3.4, ranger 0.18.0, jsonlite 2.0.0 and scales 1.4.0. The complete transitive and test dependencies are recorded in [renv.lock](../renv.lock).

```sh
Rscript --vanilla scripts/bootstrap.R
Rscript scripts/run_tests.R
```

The project uses renv activation at the repository root. Its library and default cache are local and ignored by Git. Restore may require network access and, on platforms without compatible binaries, the system tools needed to compile R packages. Normal pipeline execution does not install packages.

The smoke profile is a workflow integration check, not a model accuracy benchmark. Use the full profile for the original 61-day validation and historical test.

## Fixed data and benchmark

- `data/raw/SeoulBikeData.csv`: original source CSV, checksum verified before preprocessing.
- `data/raw/seoul_bike_sharing_demand.zip`: original archive for offline recovery.
- `data/raw/source_metadata.json`: source URL, attribution and original SHA-256 values.
- `data/reference/v1/`: fixed, previously inspected v1 evidence used for historical comparisons.
- `benchmarks/historical_v2/`: versioned v2 score tables, selected specifications, failure records and source checksums.

The published v2 benchmark tables are frozen evidence from the completed historical evaluation. If the corresponding artifact set is available locally, the pipeline can independently verify its stored predictions and model objects, rebuild its plots and replay forecasts without retraining. Fresh runs evaluate the configured candidate registry.

As a targeted numerical regression check, all five selected families were fitted again at the first historical test origin using the same model parameters. Their 24 point forecasts and available interval bounds matched the frozen values to within approximately 5.1e-12 absolute difference. The [regression evidence](../benchmarks/historical_v2/first_day_regression.csv) is separate from the historical score tables. A parallel worker check also reproduced the first 48 validation forecasts for two candidates.

## Run full benchmark

```sh
Rscript scripts/run_pipeline.R --profile=full --run-id=benchmark
Rscript scripts/verify_run.R --run-id=benchmark
```

Use `--no-cache` if an uncached run is needed. Keep the flag when verifying or resuming that same run.

The manifest captures the resolved configuration, runtime and code fingerprints. Fit and origin caches are keyed separately by the relevant model code, normalized data and dependencies. A different source or candidate registry requires a new run ID.

Floating-point and optimization differences can occur across operating systems or dependency versions. Compare candidate completion, selected IDs, common forecasts and metrics before interpreting differences. Do not use the already-inspected historical test to tune a new configuration.
