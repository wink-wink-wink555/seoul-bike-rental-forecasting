# Forecasting protocol

## Forecast origin

At the end of each day (23:00 Asia/Seoul), issue point forecasts for the next day's 00:00 to 23:00 inclusive. The model does not receive new observations inside those 24 forecast hours.

The default protocol is `v2_full_daily_monday`:

| Partition | Start | End | Days | Hours |
| --- | --- | --- | ---: | ---: |
| Initial train | 2017-12-01 | 2018-07-31 | 243 | 5,832 |
| Validation | 2018-08-01 | 2018-09-30 | 61 | 1,464 |
| Historical test | 2018-10-01 | 2018-11-30 | 61 | 1,464 |

Each candidate is attempted on every validation day. Fit on the first origin and then refit on Mondays. Between scheduled refits, the ARIMA-family model updates its state using observed history; random forest reuses its fitted trees with features recalculated from the latest available history.

Model selection uses all-hours validation RMSE, with MAE as the tie-breaker. Test performance does not select model parameters or the reference baseline. Earlier analysis of the October-November period means this is a supplementary historical evaluation, not a blind holdout.

## Baseline definitions

For target index `t`:

| ID | Forecast |
| --- | --- |
| `Naive24` | Observed count at `t - 24` |
| `Naive168` | Observed count at `t - 168` |
| `Mean7` | Mean of the previous seven days at the target hour |
| `Median7` | Median of the previous seven days at the target hour |
| `DayTypeMean28` | Mean of the same target hour over the last 28 days with matching weekday/weekend type |

Historical zeros remain eligible for every baseline. Holiday type is not a separate stratum for DayTypeMean28. Each historical source index is checked against the forecast origin.

## Scoring

All-hours RMSE is primary. MAE, sMAPE, MASE168 and signed mean bias are secondary. Operating-hour scores are labeled retrospective diagnostics, not a separate prospective target.

- RMSE: square root of the mean squared error.
- MAE: mean absolute error.
- sMAPE: mean `200 * abs(actual - prediction) / (abs(actual) + abs(prediction))`, with a zero contribution if both values are zero.
- MASE168: MAE divided by the mean absolute 168-hour seasonal-naive difference over history strictly preceding the evaluation period.
- Bias: mean predicted minus observed rentals.

The seasonal scale is fixed at 168 hours. It is computed separately for validation and historical test from the appropriate preceding history. MASE above one does not by itself mean a model lost to a baseline over the test dates.

ARIMA-family 80% and 95% intervals are evaluated by coverage, mean width and Winkler score. Random forest supplies point forecasts only. Predictions and interval lower bounds are clipped at zero; the audit checks interval nesting.

## Final historical extrapolation

After evaluation, selected models refit on the complete snapshot and forecast December 1, 2018 under a non-holiday scenario. There are no observed targets for that day in the dataset.
