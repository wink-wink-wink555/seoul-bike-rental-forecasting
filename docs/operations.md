# Operations

Run commands from the repository root with the project dependency environment restored.

## CLI

```sh
Rscript scripts/run_pipeline.R --help
Rscript scripts/run_pipeline.R --profile=full --run-id=benchmark
Rscript scripts/run_pipeline.R --profile=smoke --run-id=smoke --no-cache
```

| Option | Meaning |
| --- | --- |
| `--profile=full\|smoke` | Evaluate all configured candidates/days or the lightweight integration profile |
| `--run-id=ID` | Stable run directory; generated automatically if omitted |
| `--stages=...` | Comma-separated ordered stage names or `all` |
| `--config-dir=PATH` | Directory containing the three configuration JSON files |
| `--artifacts-root=PATH` | Optional output and cache location |
| `--no-cache` | Bypass fitted-model and backtest cache reads/writes |

The Windows wrapper `scripts/run_pipeline.ps1` accepts matching named parameters where the local PowerShell execution policy permits it. The direct `Rscript` interface does not require a PowerShell script or any execution-policy changes.

## Stages

| Stage | Inputs / prerequisite | Result |
| --- | --- | --- |
| `prepare` | Official snapshot | Clean run data, schema and quality evidence |
| `diagnostics` | prepare | Training statistics and time-series diagnostics |
| `validate` | prepare | Complete candidate backtests, scores and locked selection |
| `evaluate` | prepare, validate | Historical test predictions, metrics and pre-test models |
| `forecast` | prepare, validate | Final models and historical next-day predictions |
| `report` | diagnostics, evaluate, forecast | English PNGs and a short run summary (optional) |
| `audit` | diagnostics, evaluate, forecast | Independent numerical and artifact checks |

To run the numerical pipeline without a run summary:

```sh
Rscript scripts/run_pipeline.R --run-id=without-summary --stages=prepare,diagnostics,validate,evaluate,forecast,audit
```

Add `report,audit` later if plots are needed. The audit checks plots and summary links when those artifacts exist.

## Resume and verification

Resume a failed or partial run using the same ID, profile, configuration directory and cache flag. Completed computational stages are skipped. Configuration/source/dependency mismatches require a new run ID; this prevents mixed artifacts.

```sh
Rscript scripts/run_pipeline.R --run-id=benchmark --stages=evaluate,forecast,report,audit
Rscript scripts/verify_run.R --run-id=benchmark
```

For a smoke run created with `--no-cache`:

```sh
Rscript scripts/verify_run.R --profile=smoke --run-id=smoke --no-cache
```

The historical v2 artifact set, when available locally, uses ID `historical-v2`. Its model, prediction and evaluation stages are marked imported. Only summary and audit stages may be rerun under that ID; use a new ID for training.

For the default historical dates, the audit also exports `audit/benchmark_delta.csv` with differences from the frozen v2 scores. The stored historical artifact set must match the frozen scores; fresh evaluations may differ because of candidate completion or runtime effects.

## Troubleshooting

| Symptom | Action |
| --- | --- |
| Required R packages missing | Run `Rscript --vanilla scripts/bootstrap.R` from the root. |
| Official CSV missing | Run `Rscript scripts/fetch_data.R` to unpack the local archive. Use `--download` only when the archive is absent. |
| Checksum mismatch | Restore the exact official snapshot; do not replace the expected hash. |
| Stage prerequisite missing | Complete the earlier named stages for the same run. |
| Fit timeout or convergence failure | Inspect `audit/candidate_failures.csv` and worker logs; do not treat failed candidates as scored forecasts. |
| Quality check fails | Inspect `audit/validation_summary.md` and `metadata/run_manifest.json`; invalid outputs are not marked complete. |

Parallelism, timeout, tree count and image resolution live in [runtime.json](../config/runtime.json). Use lower parallelism if machine resources are constrained. Large caches are local artifacts; preserve any run directories that are needed for subsequent verification.
