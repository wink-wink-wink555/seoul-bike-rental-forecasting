# Benchmark results

The historical v2 results use the fixed 61-day validation and 61-day historical test. Every method is scored on the same timestamps. This is previously inspected historical evidence, not a new blind test or deployment result.

## All-hours comparison

| Model | Validation RMSE | Test RMSE | Test MAE | Test MASE168 |
| --- | ---: | ---: | ---: | ---: |
| RandomForest | 470.005 | 443.390 | 289.249 | 1.0285 |
| Mean7 | 498.559 | 452.327 | 308.002 | 1.0952 |
| DayTypeMean28 | 481.235 | 458.132 | 282.198 | 1.0035 |
| SARIMA24 | 486.807 | 460.089 | 304.916 | 1.0843 |
| SARIMAX24 | 478.759 | 469.089 | 312.218 | 1.1102 |
| DHR_ARIMA | 500.223 | 496.785 | 339.397 | 1.2069 |
| Median7 | 526.548 | 528.607 | 314.346 | 1.1178 |
| ARIMA | 667.475 | 606.216 | 488.248 | 1.7362 |
| Naive168 | 666.452 | 610.054 | 378.691 | 1.3466 |
| Naive24 | 592.950 | 611.216 | 359.341 | 1.2778 |

Each phase contains 1,464 hours per model. RandomForest is the lowest-RMSE model on both validation (470.005) and historical test (443.390). The baseline chosen on validation is DayTypeMean28 (481.235 validation RMSE); its historical test RMSE is 458.132.

RandomForest reduces test RMSE by 3.22% relative to that reference, and by 1.98% relative to Mean7. DayTypeMean28 nevertheless has lower test MAE. SARIMAX24 beats SARIMA24 on validation RMSE, but not on historical test RMSE. These rankings do not demonstrate superiority on an unseen deployment.

![Benchmark comparison](assets/benchmark_comparison.png)

## Retrospective operating-hour comparison

There are 151 non-operating hours in the historical test (10.31%), leaving 1,313 operating hours. The operating-only subset is diagnostic; it is not known at the forecast origin.

| Model | RMSE | MAE | MASE168 |
| --- | ---: | ---: | ---: |
| DayTypeMean28 | 340.760 | 213.883 | 0.7606 |
| RandomForest | 369.389 | 237.634 | 0.8450 |
| SARIMAX24 | 369.862 | 250.430 | 0.8905 |
| SARIMA24 | 370.195 | 247.094 | 0.8786 |
| Mean7 | 390.565 | 262.617 | 0.9338 |
| DHR_ARIMA | 394.782 | 278.335 | 0.9897 |
| Median7 | 441.162 | 254.292 | 0.9042 |
| Naive24 | 510.486 | 293.723 | 1.0445 |
| Naive168 | 540.637 | 329.754 | 1.1726 |
| ARIMA | 581.296 | 459.804 | 1.6350 |

DayTypeMean28 has the lowest operating-hour RMSE and MAE. This distinction matters when interpreting the all-hours RandomForest result.

## Prediction intervals

| Model | Nominal level | Observed coverage | Mean width | Winkler score |
| --- | ---: | ---: | ---: | ---: |
| ARIMA | 80% | 89.21% | 2042.65 | 2288.37 |
| ARIMA | 95% | 98.02% | 2798.11 | 3011.76 |
| DHR_ARIMA | 80% | 81.22% | 1050.87 | 1813.12 |
| DHR_ARIMA | 95% | 90.64% | 1529.10 | 2906.30 |
| SARIMA24 | 80% | 78.01% | 919.76 | 1716.61 |
| SARIMA24 | 95% | 88.32% | 1358.40 | 2832.70 |
| SARIMAX24 | 80% | 80.46% | 1035.24 | 1759.86 |
| SARIMAX24 | 95% | 90.16% | 1499.03 | 2764.86 |

The all-hours 95% coverage for SARIMA24 is 88.32% and for SARIMAX24 is 90.16%. The selected ARIMA-family models retain residual serial correlation; uncertainty is not fully calibrated. RandomForest provides point predictions only.

## Evidence and regression

- [Validation scores](../benchmarks/historical_v2/validation_model_comparison.csv)
- [Test scores and percentage improvements](../benchmarks/historical_v2/test_model_comparison.csv)
- [Interval calibration](../benchmarks/historical_v2/prediction_interval_coverage.csv)
- [Selected candidate registry](../benchmarks/historical_v2/selected_arima_specifications.csv)
- [Candidate failures](../benchmarks/historical_v2/candidate_failures.csv)
- [First-day numerical regression](../benchmarks/historical_v2/first_day_regression.csv)
- [Independent quality checks](../benchmarks/historical_v2/quality_checks.csv)
- [Saved model object checks](../benchmarks/historical_v2/model_object_checks.csv)

The frozen benchmark retains the original data and model evidence. A fresh fit of each of the five selected model families at the first historical test origin reproduced the stored 24 hourly forecasts (and the statistical prediction intervals where available), with maximum absolute differences at or below approximately 5.1e-12. This is a targeted numerical regression, not a new full candidate search.

See the [forecasting protocol](forecasting-protocol.md) and [model card](model-card.md) for scope and limitations.
