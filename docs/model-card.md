# Model card

**Task:** Predict observed hourly bicycle rentals one day ahead for a fixed city-wide Seoul dataset.

**Model output:** Nonnegative point forecasts for 24 hours. ARIMA-family models also provide nominal 80% and 95% prediction intervals.

**Reference model:** DayTypeMean28, selected among five transparent baselines by all-hours validation RMSE.

## Intended use

The project is a historical forecasting benchmark and reproducible batch pipeline. It can inform how a day-ahead demand model might be evaluated for mobility operations. It is not a deployed dispatch, inventory allocation or pricing system.

The data contain no station-level inventory, capacity limits or rebalancing costs. The model estimates rentals that took place, not unmet demand during service shutdowns.

## Evidence

The full v2 benchmark compares ten methods over 1,464 common test hours, including 1,313 operating hours. Random forest has the lowest all-hours test RMSE (443.390), while DayTypeMean28 has the lowest all-hours MAE (282.198) and the lowest retrospective operating-hours RMSE (340.760) and MAE (213.883). The [benchmark results](benchmark-results.md) show both scopes side by side.

Pre-test residual diagnostics show remaining serial correlation. In particular, the seasonal model intervals fall short of nominal 95% coverage on all test hours. Model and engineering audit success does not imply that the statistical assumptions hold.

## Limitations

- The snapshot contains one year of data. Stability across years, cities and unseen demand regimes is unknown.
- The historical test period has been inspected previously; it is not independent evidence of new model generalization.
- Service closures can create structural zeros and large forecast misses. Ex-post operating labels are not prospective model features.
- The project does not have archived weather forecasts. Weather regressors use observed lagged values, not measured target-day weather.
- The random forest has no calibrated prediction intervals. The ARIMA-family interval coverage is reported empirically, rather than assumed calibrated.
- The December 1, 2018 extrapolation has no observed targets in the source. It is not a present-day forecast.

## Deployment prerequisites

A prospective deployment would need a current hourly data feed, verified calendar and operating plans, a defined weather-forecast information set, monitoring against fresh observations, and a separate holdout or prospective evaluation. The repository does not assume that these have been provided.
