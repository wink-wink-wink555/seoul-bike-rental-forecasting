# Architecture

The repository is organized as an R-native batch forecasting application. It is intentionally not a web service or a published R package. The `DESCRIPTION` file declares dependencies for renv; the command-line application loads the modules in `R/`.

## Module boundaries

| Area | Modules | Responsibility |
| --- | --- | --- |
| Runtime | `runtime.R`, `config.R`, `artifact_store.R` | Dependency checks, configuration parsing, run identity, paths, I/O, cache keys |
| Ingestion | `data_ingestion.R`, `data_validation.R` | Verify source, normalize the hourly axis, validate schema |
| Features | `feature_engineering.R`, `baseline_models.R` | Calendar regressors, lagged observations, transparent baseline forecasts |
| Models | `arima_models.R`, `random_forest_models.R` | Train and predict from explicit engine/data context and model specifications |
| Selection | `backtesting.R`, `model_selection.R`, `metrics.R` | Rolling-origin evaluation, candidate failure accounting and selection |
| Evaluation | `evaluation.R`, `forecasting.R`, `diagnostics.R` | Locked-candidate test forecasts, interval/error analysis, full-history forecast |
| Delivery | `visualization.R`, `reporting.R`, `auditing.R` | Plots, optional concise run summary, independent artifact checks |
| Orchestration | `pipeline.R` | Named stages, prerequisites, status tracking and execution logs |

```mermaid
flowchart TD
    C[JSON configuration] --> P[Pipeline context]
    D[Official snapshot + checksum] --> Prep[prepare]
    P --> Prep
    Prep --> H[(Run-scoped normalized data)]
    H --> Diag[diagnostics]
    H --> Val[validate]
    Val --> Sel[(Locked model specifications)]
    Val --> V[(Validation forecasts and metrics)]
    Sel --> Test[evaluate]
    H --> Test
    Sel --> Future[forecast]
    H --> Future
    Test --> T[(Test predictions and metrics)]
    Future --> F[(24-hour forecast + RDS)]
    Diag --> Report[report - optional]
    T --> Report
    F --> Report
    V --> Audit[audit]
    T --> Audit
    F --> Audit
```

## State and data ownership

Modules define functions rather than running stages when sourced. The run context contains the resolved protocol, selected profile, paths and fingerprints; model engines receive data, model parameters and runtime settings explicitly.

Only `prepare` writes normalized daily and hourly records. These records belong to a run, not to a mutable shared processed-data directory. `validate` writes specifications using development metrics; `evaluate` and `forecast` consume the saved selection. `report` reads output data and does not fit models.

The cache is separate from the run directory, partitioned by engine and input signature. Model code, normalized data, protocol, candidate parameters, training runtime and dependency versions participate in the signature. Complete origin results and valid fits can be reused; incomplete candidates are retried.

The manifest records each completed or failed stage. A run may resume only with its original configuration, source and runtime fingerprints for computational stages. Re-rendering summaries and verifying completed runs are allowed without refitting.

## Artifact schemas

Machine-readable CSVs retain stable model identifiers such as `SARIMA24` and `DayTypeMean28`. Prediction tables share the following columns:

| Column | Meaning |
| --- | --- |
| `model`, `candidate` | Model family and exact candidate identifier |
| `index`, `origin_index` | One-based target and last-observed hourly indices |
| `horizon` | Target hour offset from origin, 1 to 24 |
| `forecast_day`, `timestamp` | Calendar date and Seoul local timestamp |
| `actual`, `operating` | Retrospective target and service label |
| `prediction` | Nonnegative point forecast |
| `lo80`, `hi80`, `lo95`, `hi95` | ARIMA-family prediction interval bounds; missing when unsupported |

Model specification tables explicitly distinguish `nonseasonal_p/d/q` and `seasonal_p/d/q` to avoid case-insensitive column collisions. Individual pre-test and final RDS objects are stored with lower-case file names.
