# Historical v2 benchmark

These files preserve the completed historical benchmark, using the 61-day validation protocol and the previously inspected 61-day October-November test. The default pipeline uses the same model registry and information boundaries.

| File | Contents |
| --- | --- |
| `validation_model_comparison.csv` | All-hours and retrospective operating-hour validation scores |
| `test_model_comparison.csv` | All-hours and retrospective operating-hour test scores |
| `baseline_validation_comparison.csv` | Five baseline validation scores |
| `strongest_baseline_selection.csv` | Baseline selected before test scoring |
| `selected_arima_specifications.csv` | Selected ARIMA-family candidates |
| `selected_rf_specification.json` | Selected random forest and features |
| `prediction_interval_coverage.csv` | Empirical interval statistics |
| `candidate_failures.csv` | Incomplete ARIMA candidate records |
| `source_checksums.json` | Hashes of the original preserved core data, predictions, metrics and model files |
| `first_day_regression.csv` | Targeted fresh-fit regression of all five selected model families |
| `quality_checks.csv` | Independent checks for the stored v2 benchmark artifacts |
| `model_object_checks.csv` | Model order, parameter, covariance and diagnostic checks |
| `arima_forecast_replay.csv` | Forecasts replayed from each saved ARIMA-family model |

Numerical benchmark values are preserved from the original v2 evaluation. The selected-specification CSV uses distinct, explicit ordinary and seasonal column names; the source checksum record names the original files for provenance. The separate regression file records a fresh fit at the first test origin (2018-09-30 23:00) under the locked R environment; point and available interval forecasts were compared with the saved first-day forecasts. It does not represent a new full candidate search.

Run artifacts and caches are intentionally not versioned here. If the historical v2 artifact set is available locally, verify it via `Rscript scripts/verify_run.R --run-id=historical-v2`. A clean checkout can run the full pipeline to produce its own artifact set.

See [benchmark results](../../docs/benchmark-results.md) and the [forecasting protocol](../../docs/forecasting-protocol.md).
