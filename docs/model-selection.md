# Model selection

The candidate registry is stored in [model_candidates.json](../config/model_candidates.json). Candidate IDs are stable because they identify saved specifications, backtest results and reference evidence.

## Statistical model families

| Family | Structure |
| --- | --- |
| `ARIMA` | Nonseasonal autoregressive integrated moving-average model |
| `SARIMA24` | Seasonal ARIMA with a 24-hour seasonal period |
| `DHR_ARIMA` | Daily/weekly Fourier regressors and calendar terms with ARIMA errors |
| `SARIMAX24` | Calendar-augmented seasonal ARIMA with 24-hour errors |

The registry includes ordinary and seasonal orders, raw or log1p target transformations, expanding or bounded training windows, Fourier terms, weekend interactions and optional weather lagged by 24 hours.

Fit checks remove regressors with no variation after differencing and rank-deficient columns. Forecasting uses the retained column set from the fit. The model engine attempts maximum likelihood, falls back to CSS-ML when necessary, and requires finite coefficients and finite positive coefficient variances.

The original v2 registry has 19 initial and nine refinement candidates. Each candidate attempts the full 61-day rolling validation. The refinement group is evaluated under the same protocol; it does not inspect test scores. Failed candidates are excluded from the ranking with their reason recorded.

The frozen benchmark selected:

| Family | Candidate | Window |
| --- | --- | --- |
| ARIMA | `A_raw_312_84d` | 84 days |
| DHR_ARIMA | `D_raw_202_K5_weekend_84d_refined` | 84 days |
| SARIMA24 | `S_raw_101_011_full` | Expanding |
| SARIMAX24 | `C_raw_202_101_fullcalendar_84d` | 84 days |

See [selected specifications](../benchmarks/historical_v2/selected_arima_specifications.csv) for the full order and regressor definitions.

## Random forest

The seven random forest candidates use R-native `ranger`. Default benchmark settings fix 400 trees, a maximum depth of 20 and seed 20261026. Candidate parameters vary the training window, minimum leaf size, feature fraction, optional lagged weather and target scale.

Features are calculated as of the origin:

- 24-, 48-, 168- and 336-hour rental lags.
- Seven-day same-hour mean.
- Mean and population standard deviation of the latest 24 and 168 hours.
- Last observed count and the complete previous-day hourly profile.
- Hour of day, weekday/weekend, holiday and cyclic hour features.
- Optional weather measurements from 24 hours before each target hour.

The historical winner, `RF_raw_84_leaf5_weather`, uses an 84-day training window, minimum leaf size five, feature fraction 0.8, lagged weather and the raw target scale. The feature schema and parameters are retained in [selected_rf_specification.json](../benchmarks/historical_v2/selected_rf_specification.json).

## Diagnostics and failure policy

Training-only stationarity checks, ACF/PACF, residual tests and information criteria support interpretation. Information criteria are compared only within compatible transformation, differencing and training-window groups. They do not replace rolling validation scores.

Nonconvergence, invalid covariance and elapsed time limits are recorded as failures, not assigned artificial error scores. A failed candidate is not evidence that its predictions would necessarily be worse. The [historical failure registry](../benchmarks/historical_v2/candidate_failures.csv) contains four such ARIMA-family failures; 24 ARIMA-family and seven forest candidates completed.
