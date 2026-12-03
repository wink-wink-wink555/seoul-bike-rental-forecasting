# Seoul Bike Rental Forecasting

Day-ahead forecasting of hourly bike rentals in Seoul. The project implements a complete R workflow from a checksum-verified data snapshot to rolling-origin model selection, historical evaluation, saved models and 24-hour forecasts.

The primary objective is to compare forecast accuracy under the same information constraints and forecast origins, not to assume that a more complex model is a better one.

![Historical forecasts over a representative test week](docs/assets/day_ahead_week.png)

## Benchmark

The historical v2 benchmark covers 1,464 consecutive test hours from October through November 2018, of which 1,313 were operating hours and 151 were service-closure hours. All five model families and five transparent baselines are compared under both scopes.

| Model | All-hours RMSE | All-hours MAE | Operating-hours RMSE | Operating-hours MAE |
| --- | ---: | ---: | ---: | ---: |
| **RandomForest** | **443.390** | 289.249 | 369.389 | 237.634 |
| Mean7 | 452.327 | 308.002 | 390.565 | 262.617 |
| DayTypeMean28 | 458.132 | **282.198** | **340.760** | **213.883** |
| SARIMA24 | 460.089 | 304.916 | 370.195 | 247.094 |
| SARIMAX24 | 469.089 | 312.218 | 369.862 | 250.430 |
| DHR_ARIMA | 496.785 | 339.397 | 394.782 | 278.335 |
| Median7 | 528.607 | 314.346 | 441.162 | 254.292 |
| ARIMA | 606.216 | 488.248 | 581.296 | 459.804 |
| Naive168 | 610.054 | 378.691 | 540.637 | 329.754 |
| Naive24 | 611.216 | 359.341 | 510.486 | 293.723 |

Errors are in rentals per hour; lower is better. All-hours RMSE is the primary metric. Random forest improves it by 3.22% over the validation-selected baseline (DayTypeMean28), while DayTypeMean28 has the lowest all-hours MAE and the lowest operating-hours RMSE and MAE. The seven-day mean also outperforms both seasonal ARIMA models on all-hours test RMSE. Operating-hours scores are retrospective, using the observed service status rather than a forecast-time feature.

![Selected models versus transparent baselines on all-hours test RMSE](docs/assets/benchmark_comparison.png)

See [benchmark results](docs/benchmark-results.md) for the validation scores, interval coverage and interpretation. The underlying versioned CSV files are in [benchmarks/historical_v2](benchmarks/historical_v2/README.md). These are previously inspected historical results, not a new blind test.

## Quick start

Use R 4.6.1 for the locked benchmark environment. Clone the repository, then restore its dependencies:

```sh
git clone https://github.com/wink-wink-wink555/seoul-bike-rental-forecasting.git
cd seoul-bike-rental-forecasting
Rscript --vanilla scripts/bootstrap.R
```

Run a small end-to-end check, then the full pipeline:

```sh
Rscript scripts/run_pipeline.R --profile=smoke --run-id=smoke
Rscript scripts/run_pipeline.R --profile=full --run-id=benchmark
```

The smoke profile uses two validation days, two test days, one ARIMA candidate and one 32-tree forest. It exercises the workflow without producing comparable benchmark scores. Full evaluation searches all 28 registered ARIMA-family candidates and seven 400-tree forests; uncached runs can take considerably longer.

On Windows systems where local PowerShell scripts are permitted, the PowerShell entry point provides the same options:

```powershell
.\scripts\run_pipeline.ps1 -Profile full -RunId benchmark
```

If the local execution policy restricts unsigned PowerShell scripts, use the `Rscript` commands above.

Run the unit tests or verify an existing full run:

```sh
Rscript scripts/run_tests.R
Rscript scripts/verify_run.R --run-id=benchmark
```

To continue a partial run, pass its existing run ID and the same configuration. Completed computational stages are not repeated. For example, to regenerate the plots and run summary from a completed run:

```sh
Rscript scripts/run_pipeline.R --run-id=benchmark --stages=report,audit
```

The `report` stage is optional and writes a short operational summary rather than a standalone report. See [operation and troubleshooting](docs/operations.md) for stage dependencies and other CLI options.

## Forecasting workflow

```mermaid
flowchart LR
    A[Official UCI snapshot] --> B[Validate and prepare]
    B --> C[Training diagnostics]
    B --> D[Candidate backtests]
    D --> E[Validation selection]
    E --> F[Historical test]
    E --> G[Next-day forecast]
    C --> H[Run summary and plots]
    F --> H
    G --> H
    F --> I[Independent audit]
    G --> I
```

- Each forecast is issued at 23:00 Seoul time for the following 24 hours.
- ARIMA, SARIMA, dynamic harmonic regression with ARIMA errors (DHR_ARIMA), calendar-augmented SARIMA (SARIMAX24), and random forest share the same validation origins.
- Candidate models are selected on complete validation RMSE, with MAE as the tie-breaker. Models refit on the first forecast day and every Monday thereafter under the default protocol.
- Five calendar-aware or seasonal-naive baselines are retained. All forecasts use only observations available at the origin and known calendar information.
- Data integrity, forecast horizons, source-time boundaries, metrics and saved model objects are checked independently.

## Data and protocol

The frozen [UCI Seoul Bike Sharing Demand](https://doi.org/10.24432/C5F62R) snapshot contains 8,760 consecutive hourly observations from December 2017 through November 2018. It includes 295 zero-rental hours during service closures; none are removed.

| Partition | Dates | Hours |
| --- | --- | ---: |
| Initial training | 2017-12-01 to 2018-07-31 | 5,832 |
| Validation | 2018-08-01 to 2018-09-30 | 1,464 |
| Historical test | 2018-10-01 to 2018-11-30 | 1,464 |

[Data contract](docs/data-contract.md) | [Forecasting protocol](docs/forecasting-protocol.md) | [Model selection](docs/model-selection.md)

## Repository layout

```text
R/             Forecasting, backtesting, evaluation and artifact modules
config/        Forecast protocol, candidate registry and runtime settings
scripts/       CLI, dependency bootstrap, tests and run verification
data/raw/      Immutable official source files and source metadata
data/reference Historical v1 reference inputs
benchmarks/    Versioned historical v2 benchmark evidence
tests/         Unit and regression checks
docs/          Technical documentation and selected plots
renv.lock      Locked dependency environment
artifacts/     Local generated outputs and fitted-model cache (ignored by Git)
```

Configuration lives in [config](config): `forecast_protocol.json` specifies the information and evaluation contract, `model_candidates.json` defines the search space, and `runtime.json` controls execution resources and caching. The implementation uses R modules and JSON configuration; it does not require a Python runtime, web service or database.

## Run outputs

Each run writes its own directory under `artifacts/runs/<run_id>/`.

| Location | Contents |
| --- | --- |
| `data/` | Validated hourly/daily records, split information and quality checks |
| `metadata/` | Resolved configuration, package versions, fingerprints and stage status |
| `metrics/` | Candidate, validation, test, error-breakdown and interval scores |
| `predictions/` | Backtest predictions and next-day forecasts |
| `models/` | Selected specifications and fitted RDS objects |
| `diagnostics/` | Stationarity, residual and feature analyses |
| `plots/` | Generated PNGs and plot inventory |
| `reports/run_summary.md` | Optional run-level summary |
| `audit/` | Source-time evidence, independent checks and model replay results |
| `logs/` | Stage execution and worker messages |

The next-day artifact forecasts **2018-12-01**, the day after this fixed snapshot, under a non-holiday scenario. It is not a forecast of present-day demand.

## Documentation

- [Architecture](docs/architecture.md)
- [Reproducibility](docs/reproducibility.md)
- [Operations](docs/operations.md)
- [Model card and limitations](docs/model-card.md)
- [Contributing](CONTRIBUTING.md)

## Data attribution

Seoul Bike Sharing Demand, UCI Machine Learning Repository, DOI [10.24432/C5F62R](https://doi.org/10.24432/C5F62R). The recorded dataset license is CC BY 4.0. The original CSV, archive, source URL and checksums are retained in [data/raw](data/raw). See [data attribution and handling](data/README.md).
