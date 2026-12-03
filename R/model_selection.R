best_candidate <- function(scores) {
  scores <- scores[scores$subset == "all", ]
  if (!nrow(scores)) stop("No eligible candidates")
  scores$candidate[order(scores$RMSE, scores$MAE)][1L]
}

select_arima_specs <- function(scores, specs) {
  groups <- split(scores[scores$subset == "all", ], scores$model[scores$subset == "all"])
  winners <- vapply(groups, best_candidate, character(1))
  stats::setNames(specs[unname(winners)], names(winners))
}

save_arima_selection <- function(ctx, specs, selected, metrics) {
  write_csv(ctx, "models", "arima_candidate_specifications.csv", do.call(rbind, lapply(specs, spec_to_row)))
  write_csv(ctx, "models", "selected_arima_specifications.csv", do.call(rbind, lapply(selected, spec_to_row)))
  write_rds(ctx, "models", "candidate_specs.rds", specs)
  write_rds(ctx, "models", "selected_arima_specs.rds", selected)
  write_csv(ctx, "metrics", "arima_validation_metrics.csv", metrics)
}

training_information_criteria <- function(runs, specs) {
  rows <- lapply(runs, function(run) {
    if (!nrow(run$refits)) return(NULL)
    z <- run$refits[1L, , drop = FALSE]
    z$complete_validation <- run$complete
    z
  })
  info <- do.call(rbind, rows)
  registry <- do.call(rbind, lapply(specs, spec_to_row))
  info <- merge(info, registry[, c("id", "family", "transform", "window_days",
                                   "nonseasonal_d", "seasonal_d")],
                by.x = "candidate", by.y = "id", all.x = TRUE)
  info$comparison_group <- with(info, paste(transform, training_start_index, training_end_index,
                                            nonseasonal_d, seasonal_d, sep = "_"))
  info$rank_within_group <- ave(info$AICc, info$comparison_group, FUN = function(x) rank(x, ties.method = "min"))
  info
}

optimization_history <- function(initial, selected, scores) {
  do.call(rbind, lapply(names(selected), function(name) {
    reference <- if (name %in% names(initial)) name else "SARIMA24"
    if (!reference %in% names(initial)) return(NULL)
    before <- initial[[reference]]$id
    after <- selected[[name]]$id
    a <- scores$RMSE[scores$candidate == before & scores$subset == "all"]
    b <- scores$RMSE[scores$candidate == after & scores$subset == "all"]
    data.frame(family = name, initial_candidate = before, final_candidate = after,
               initial_validation_RMSE = a, final_validation_RMSE = b,
               change_percent = 100 * (b / a - 1),
               reason = "Same complete validation protocol; selection uses validation RMSE only")
  }))
}

validate_arima_candidates <- function(ctx, data, days, scale) {
  cfg <- ctx$config
  engine <- new_arima_engine(ctx, data)
  specs <- cfg$arima
  initial_specs <- specs[cfg$initial]
  initial_runs <- run_arima_batch(ctx, engine, initial_specs, days, "validation_full")
  initial <- export_backtest(initial_runs, scale, "validation_full")
  first <- select_arima_specs(initial$metrics, initial_specs)
  write_csv(ctx, "metrics", "initial_candidate_validation_metrics.csv", initial$metrics)
  write_rds(ctx, "models", "initial_selected_arima_specs.rds", first)

  runs <- initial_runs
  metrics <- initial$metrics
  predictions <- initial$predictions
  refits <- initial$refits
  failures <- initial$failures
  if (length(cfg$refinement)) {
    extra <- run_arima_batch(ctx, engine, specs[cfg$refinement], days, "validation_targeted")
    more <- export_backtest(extra, scale, "validation_targeted")
    runs <- c(runs, extra)
    metrics <- rbind(metrics, more$metrics)
    predictions <- rbind(predictions, more$predictions)
    refits <- rbind(refits, more$refits)
    failures <- rbind(failures, more$failures)
  }
  selected <- select_arima_specs(metrics, specs)
  if (cfg$profile == "full" && !setequal(names(selected), unique(vapply(specs, `[[`, character(1), "family")))) {
    stop("At least one model family has no complete candidate")
  }
  save_arima_selection(ctx, specs, selected, metrics)
  write_csv(ctx, "predictions", "arima_validation_predictions.csv", predictions)
  write_csv(ctx, "audit", "validation_refit_log.csv", refits)
  write_csv(ctx, "diagnostics", "arima_validation_weekday_coverage.csv",
            weekday_coverage(predictions, include_family = TRUE))
  write_csv(ctx, "metrics", "optimization_history.csv", optimization_history(first, selected, metrics))
  write_csv(ctx, "diagnostics", "training_information_criteria.csv", training_information_criteria(runs, specs))

  origins <- c(max(which(data$date <= cfg$protocol$initial_end)),
               max(which(data$date < cfg$protocol$test_start)))
  checks <- list()
  for (name in names(selected)) {
    for (origin in origins) {
      object <- fit_arima(engine, origin, selected[[name]])
      z <- diagnose_arima(object, selected[[name]])
      z$diagnostic_origin <- as.character(data$date[origin])
      checks[[length(checks) + 1L]] <- z
    }
  }
  write_csv(ctx, "diagnostics", "training_diagnostics_two_origins.csv", do.call(rbind, checks))
  list(selected = selected, predictions = predictions, failures = failures)
}

validate_rf_candidates <- function(ctx, data, days, scale) {
  cfg <- ctx$config
  engine <- new_rf_engine(ctx, data)
  specs <- cfg$random_forest
  write_csv(ctx, "models", "rf_candidate_specifications.csv", do.call(rbind, lapply(specs, as.data.frame)))
  write_csv(ctx, "audit", "rf_feature_time_audit.csv",
            engine$frame[, c("index", "origin_index", "max_source_index", "forecast_day", "horizon")])
  runs <- lapply(specs, function(spec) {
    message("Starting random forest validation: ", spec$id)
    run_rf_origins(engine, spec, days, "validation_full")
  })
  out <- export_backtest(runs, scale, "rf_validation_full")
  write_csv(ctx, "metrics", "rf_validation_metrics.csv", out$metrics)
  write_csv(ctx, "predictions", "rf_validation_predictions.csv", out$predictions)
  write_csv(ctx, "audit", "rf_validation_refit_log.csv", out$refits)
  write_csv(ctx, "diagnostics", "rf_validation_weekday_coverage.csv", weekday_coverage(out$predictions))
  best <- best_candidate(out$metrics)
  spec <- specs[[best]]
  selection <- c(spec, list(trees = engine$trees, selection_metric = "all_hours_validation_RMSE",
                            validation_end = as.character(max(days)), validation_hours = 24L * length(days),
                            test_used_for_selection = FALSE, test_previously_inspected = TRUE,
                            refit_weekday = cfg$protocol$refit_weekday, signature = engine$signature,
                            feature_columns = rf_cols_for(engine, spec), backend = "R ranger",
                            ranger_version = as.character(utils::packageVersion("ranger"))))
  write_json(ctx, "models", "selected_rf_specification.json", selection)
  write_csv(ctx, "metadata", "rf_environment.csv",
            data.frame(item = c("implementation", "R", "ranger", "seed", "trees"),
                       value = c("R ranger", R.version.string, selection$ranger_version,
                                 cfg$protocol$seed, engine$trees)))
  list(selected = spec, predictions = out$predictions, failures = out$failures)
}

validate_models <- function(ctx) {
  data <- read_hourly(ctx)
  p <- ctx$config$protocol
  days <- phase_days(ctx, "validation")
  scale <- scale_at(data$count, max(which(data$date < p$validation_start)))
  arima <- validate_arima_candidates(ctx, data, days, scale)
  rf <- validate_rf_candidates(ctx, data, days, scale)
  write_csv(ctx, "audit", "candidate_failures.csv", rbind(arima$failures, rf$failures))
  val_baselines <- baseline_predictions(data, days, p)
  write_csv(ctx, "audit", "baseline_source_time_audit.csv", data.frame(attr(val_baselines, "audit"), phase = "validation"))
  ids <- vapply(arima$selected, `[[`, character(1), "id")
  predictions <- do.call(rbind, lapply(list(
    val_baselines, arima$predictions[arima$predictions$candidate %in% ids, ],
    rf$predictions[rf$predictions$candidate == rf$selected$id, ]), align_predictions))
  write_csv(ctx, "predictions", "validation_predictions_selected.csv", predictions)
  scores <- score_predictions(predictions, scale)
  write_csv(ctx, "metrics", "validation_model_comparison.csv", scores)
  baseline <- scores[scores$model %in% baseline_ids & scores$subset == "all", ]
  baseline <- baseline[order(baseline$RMSE, baseline$MAE), ]
  write_csv(ctx, "metrics", "baseline_validation_comparison.csv", baseline)
  write_csv(ctx, "metrics", "strongest_baseline_selection.csv",
            data.frame(model = baseline$model[1],
                       selection = "Minimum all-hours validation RMSE; no test-based selection"))
  message("Selection locked: ", paste(ids, collapse = ", "), "; ", rf$selected$id,
          "; reference baseline: ", baseline$model[1])
  invisible(NULL)
}
