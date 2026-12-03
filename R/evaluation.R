model_filename <- function(family, role) {
  paste0(if (family == "RandomForest") "random_forest" else tolower(family), "_", role, ".rds")
}

selected_rf_spec <- function(ctx) {
  selected <- read_json(ctx, "models", "selected_rf_specification.json")
  spec <- ctx$config$random_forest[[selected$id]]
  if (is.null(spec)) stop("Selected random forest is not in the resolved configuration")
  spec
}

baseline_improvement <- function(metrics, strongest) {
  metrics$RMSE_improvement_over_Naive168_percent <- NA_real_
  metrics$RMSE_improvement_over_strongest_baseline_percent <- NA_real_
  for (subset in unique(metrics$subset)) {
    at <- metrics$subset == subset
    for (baseline in c("Naive168", strongest)) {
      denominator <- metrics$RMSE[metrics$model == baseline & at]
      if (length(denominator) != 1L || denominator <= 0) next
      column <- if (baseline == "Naive168") "RMSE_improvement_over_Naive168_percent" else
        "RMSE_improvement_over_strongest_baseline_percent"
      metrics[[column]][at] <- 100 * (1 - metrics$RMSE[at] / denominator)
    }
    if (strongest == "Naive168") {
      metrics$RMSE_improvement_over_strongest_baseline_percent[at] <-
        metrics$RMSE_improvement_over_Naive168_percent[at]
    }
  }
  metrics
}

export_error_breakdowns <- function(ctx, data, predictions, scale) {
  weekday <- data$weekday[predictions$index]
  hour <- data$hour[predictions$index]
  day_type <- ifelse(weekday >= 6, "weekend", "weekday")
  period <- ifelse(hour <= 6, "00-06 night",
                   ifelse(hour <= 9, "07-09 morning peak",
                          ifelse(hour <= 16, "10-16 daytime",
                                 ifelse(hour <= 20, "17-20 evening", "21-23 night"))))
  write_csv(ctx, "metrics", "test_errors_by_horizon.csv", group_score(predictions, predictions$horizon, scale))
  write_csv(ctx, "metrics", "test_errors_by_day_type.csv", group_score(predictions, day_type, scale))
  write_csv(ctx, "metrics", "test_errors_by_time_of_day.csv", group_score(predictions, period, scale))
  write_csv(ctx, "metrics", "test_errors_by_operating_status.csv",
            group_score(predictions, ifelse(predictions$operating == 1, "operating", "closed"), scale))
  daily <- group_score(predictions, predictions$forecast_day, scale)
  daily$date <- as.Date(daily$group)
  write_csv(ctx, "metrics", "test_daily_errors.csv", daily)
  write_csv(ctx, "metrics", "prediction_interval_coverage.csv", interval_scores(predictions))
}

save_pretest_models <- function(ctx, engine, selected, forest, rf_spec, origin) {
  parameters <- diagnostics <- residual_table <- list()
  data <- engine$data
  for (name in names(selected)) {
    spec <- selected[[name]]
    object <- fit_arima(engine, origin, spec)
    write_rds(ctx, "models", model_filename(name, "pretest"), object)
    co <- coef(object$fit)
    se <- sqrt(diag(object$fit$var.coef))
    parameters[[name]] <- data.frame(
      model = name, candidate = spec$id, parameter = names(co), estimate = unname(co),
      std_error = unname(se), z = unname(co / se), p_asymptotic = 2 * pnorm(-abs(co / se)))
    rr <- as.numeric(residuals(object$fit))
    ii <- seq.int(object$start, origin)
    burn <- spec$order[2] + 24L * spec$seasonal[2]
    if (burn > 0L) {
      rr <- rr[-seq_len(burn)]
      ii <- ii[-seq_len(burn)]
    }
    diagnostics[[name]] <- diagnose_arima(object, spec)
    residual_table[[name]] <- data.frame(model = name, timestamp = data$timestamp[ii], residual = rr)
  }
  write_csv(ctx, "diagnostics", "selected_model_parameters.csv", do.call(rbind, parameters))
  write_csv(ctx, "diagnostics", "selected_model_diagnostics.csv", do.call(rbind, diagnostics))
  res <- do.call(rbind, residual_table)
  write_csv(ctx, "diagnostics", "selected_model_residuals.csv", res)

  pretest <- fit_rf(forest, rf_spec, ctx$config$protocol$test_start)
  write_rds(ctx, "models", model_filename("RandomForest", "pretest"), pretest)
  imp <- pretest$model$variable.importance
  imp <- imp / sum(imp)
  importance <- data.frame(feature = names(imp), impurity_importance = as.numeric(imp))
  write_csv(ctx, "diagnostics", "rf_training_feature_importance.csv",
            importance[order(-importance$impurity_importance), ])
  invisible(res)
}

compare_reference <- function(ctx, metrics, residuals) {
  old <- read_reference(ctx, "selected_model_residuals.csv")
  cmp <- rbind(data.frame(model = "SARIMA24_v1", residual = old$residual[old$model == "SARIMA24"]),
               residuals[residuals$model %in% c("SARIMA24", "SARIMAX24"), c("model", "residual")])
  structure <- do.call(rbind, lapply(split(cmp, cmp$model), function(g) {
    a <- as.numeric(acf(g$residual, lag.max = 336, plot = FALSE)$acf)[-1L]
    lags <- c(10, 24, 48, 168, 336)
    data.frame(model = g$model[1], lag = lags, acf = a[lags], n = nrow(g))
  }))
  write_csv(ctx, "diagnostics", "residual_structure_comparison.csv", structure)
  previous <- read_reference(ctx, "test_model_comparison.csv")
  current <- metrics[metrics$subset == "all", c("model", "MAE", "RMSE")]
  previous <- previous[previous$subset == "all", c("model", "MAE", "RMSE")]
  change <- merge(previous, current, by = "model", suffixes = c("_v1", "_v2"), all = TRUE)
  change$interpretation <- paste("v1 used Wednesday-anchored validation; v2 uses daily validation",
                                "and Monday refits. Previously inspected test; supplementary comparison.")
  write_csv(ctx, "metrics", "v1_v2_test_reference_comparison.csv", change)
}

evaluate_models <- function(ctx) {
  data <- read_hourly(ctx)
  cfg <- ctx$config
  p <- cfg$protocol
  initial_end <- max(which(data$date <= p$initial_end))
  pretest_end <- max(which(data$date < p$test_start))
  scale_val <- scale_at(data$count, initial_end)
  scale_test <- scale_at(data$count, pretest_end)
  write_csv(ctx, "metrics", "mase_scaling.csv",
            data.frame(evaluation = c("validation", "test"),
                       training_end_index = c(initial_end, pretest_end), lag = 168,
                       MASE_denominator = c(scale_val, scale_test)))

  selected <- read_rds(ctx, "models", "selected_arima_specs.rds")
  strongest <- read_csv(ctx, "metrics", "strongest_baseline_selection.csv")$model[1L]
  rf <- selected_rf_spec(ctx)
  engine <- new_arima_engine(ctx, data)
  forest <- new_rf_engine(ctx, data)
  days <- phase_days(ctx, "test")
  runs <- lapply(selected, function(spec) {
    message("Evaluating ", spec$id)
    run <- run_arima_origins(engine, spec, days, "test")
    if (!run$complete) stop("Test evaluation incomplete: ", spec$id, " ", paste(run$errors, collapse = "; "))
    run
  })
  rf_run <- run_rf_origins(forest, rf, days, "test")
  if (!rf_run$complete) stop("Random forest test evaluation incomplete: ", paste(rf_run$errors, collapse = "; "))
  write_csv(ctx, "predictions", "rf_test_predictions.csv", rf_run$predictions)
  write_csv(ctx, "audit", "rf_test_refit_log.csv", rf_run$refits)
  write_csv(ctx, "audit", "test_arima_refit_log.csv", do.call(rbind, lapply(runs, `[[`, "refits")))

  test_base <- baseline_predictions(data, days, p)
  audit <- read_csv(ctx, "audit", "baseline_source_time_audit.csv")
  audit <- rbind(audit[audit$phase == "validation", ], data.frame(attr(test_base, "audit"), phase = "test"))
  write_csv(ctx, "audit", "baseline_source_time_audit.csv", audit)
  predictions <- do.call(rbind, lapply(c(list(test_base), lapply(runs, `[[`, "predictions"),
                                         list(rf_run$predictions)), align_predictions))
  predictions <- predictions[order(predictions$model, predictions$index), ]
  stopifnot(all(is.finite(predictions$prediction)), all(predictions$prediction >= 0),
            all(predictions$index - predictions$origin_index == predictions$horizon))
  write_csv(ctx, "predictions", "test_predictions.csv", predictions)
  scores <- baseline_improvement(score_predictions(predictions, scale_test), strongest)
  write_csv(ctx, "metrics", "test_model_comparison.csv", scores)
  export_error_breakdowns(ctx, data, predictions, scale_test)
  res <- save_pretest_models(ctx, engine, selected, forest, rf, pretest_end)
  if (cfg$profile == "full") compare_reference(ctx, scores, res)
  print(scores[scores$subset == "all", c("model", "MAE", "RMSE", "MASE168")], row.names = FALSE)
  invisible(NULL)
}
