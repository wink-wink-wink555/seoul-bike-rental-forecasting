# Benchmark results

The historical v2 results use the fixed 61-day validation and 61-day historical test. Every method is scored on the same timestamps. This is previously inspected historical evidence, not a new blind test or deployment result.

## Point forecast comparison

| Model | Val. RMSE (all) | Val. RMSE (operating) | Test RMSE (all) | Test RMSE (operating) | Test MAE (all) | Test MAE (operating) | Test MASE168 (all) | Test MASE168 (operating) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| RandomForest | **470.005** | **393.740** | **443.390** | 369.389 | 289.249 | 237.634 | 1.0285 | 0.8450 |
| Mean7 | 498.559 | 418.794 | 452.327 | 390.565 | 308.002 | 262.617 | 1.0952 | 0.9338 |
| DayTypeMean28 | 481.235 | 398.934 | 458.132 | **340.760** | **282.198** | **213.883** | **1.0035** | **0.7606** |
| SARIMA24 | 486.807 | 411.835 | 460.089 | 370.195 | 304.916 | 247.094 | 1.0843 | 0.8786 |
| SARIMAX24 | 478.759 | 401.109 | 469.089 | 369.862 | 312.218 | 250.430 | 1.1102 | 0.8905 |
| DHR_ARIMA | 500.223 | 430.971 | 496.785 | 394.782 | 339.397 | 278.335 | 1.2069 | 0.9897 |
| Median7 | 526.548 | 425.706 | 528.607 | 441.162 | 314.346 | 254.292 | 1.1178 | 0.9042 |
| ARIMA | 667.475 | 644.013 | 606.216 | 581.296 | 488.248 | 459.804 | 1.7362 | 1.6350 |
| Naive168 | 666.452 | 598.672 | 610.054 | 540.637 | 378.691 | 329.754 | 1.3466 | 1.1726 |
| Naive24 | 592.950 | 509.287 | 611.216 | 510.486 | 359.341 | 293.723 | 1.2778 | 1.0445 |

Each phase contains 1,464 total hours per model, with 1,368 operating hours in validation and 1,313 in the historical test. The all-hours metric remains primary. RandomForest is the lowest-RMSE model on all-hours validation (470.005) and historical test (443.390). The baseline chosen on validation is DayTypeMean28 (481.235 all-hours validation RMSE); its all-hours historical test RMSE is 458.132.

RandomForest reduces all-hours test RMSE by 3.22% relative to that reference, and by 1.98% relative to Mean7. DayTypeMean28 nevertheless has lower all-hours test MAE. SARIMAX24 beats SARIMA24 on all-hours validation RMSE, but not on all-hours historical test RMSE. These rankings do not demonstrate superiority on an unseen deployment.

![All-hours benchmark comparison](assets/benchmark_comparison.png)

## Retrospective operating-hour comparison

There are 151 non-operating hours in the historical test (10.31%), leaving 1,313 operating hours. The operating-only subset is diagnostic; it is not known at the forecast origin.

DayTypeMean28 has the lowest operating-hour RMSE and MAE. This distinction matters when interpreting the all-hours RandomForest result.

## Prediction intervals

| Model | Nominal level | Coverage (all) | Coverage (operating) | Mean width (all) | Mean width (operating) | Winkler (all) | Winkler (operating) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| ARIMA | 80% | 89.21% | 92.23% | 2042.65 | 2055.44 | 2288.37 | 2268.63 |
| ARIMA | 95% | 98.02% | 98.25% | 2798.11 | 2816.93 | 3011.76 | 3005.37 |
| DHR_ARIMA | 80% | 81.22% | 87.28% | 1050.87 | 1054.34 | 1813.12 | 1456.59 |
| DHR_ARIMA | 95% | 90.64% | 95.05% | 1529.10 | 1532.22 | 2906.30 | 2120.55 |
| SARIMA24 | 80% | 78.01% | 84.16% | 919.76 | 922.15 | 1716.61 | 1366.19 |
| SARIMA24 | 95% | 88.32% | 93.37% | 1358.40 | 1361.27 | 2832.70 | 2048.80 |
| SARIMAX24 | 80% | 80.46% | 86.67% | 1035.24 | 1038.62 | 1759.86 | 1415.29 |
| SARIMAX24 | 95% | 90.16% | 95.05% | 1499.03 | 1501.04 | 2764.86 | 2048.65 |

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
