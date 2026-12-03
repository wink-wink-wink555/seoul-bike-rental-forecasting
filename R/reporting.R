markdown_table <- function(x, digits = 3L) {
  format_value <- function(v) {
    if (is.na(v)) return("-")
    if (is.numeric(v) && v != floor(v)) return(sprintf(paste0("%.", digits, "f"), v))
    as.character(v)
  }
  display <- as.data.frame(lapply(x, function(v) vapply(v, format_value, character(1))), check.names = FALSE)
  row <- function(v) paste0("| ", paste(gsub("|", "\\|", v, fixed = TRUE), collapse = " | "), " |")
  c(row(names(display)), row(rep("---", ncol(display))), apply(display, 1, row))
}

paired_scope_table <- function(scores, keys, measures, rank_by = NULL) {
  total <- scores[scores$subset == "all", c(keys, measures), drop = FALSE]
  operating <- scores[scores$subset == "operating", c(keys, measures), drop = FALSE]
  names(total)[match(measures, names(total))] <- paste("All-hours", measures)
  names(operating)[match(measures, names(operating))] <- paste("Operating-hours", measures)
  paired <- merge(total, operating, by = keys, all.x = TRUE, sort = FALSE)
  order_by <- if (is.null(rank_by)) do.call(order, paired[keys]) else order(paired[[paste("All-hours", rank_by)]])
  columns <- c(keys, as.vector(rbind(paste("All-hours", measures), paste("Operating-hours", measures))))
  paired[order_by, columns, drop = FALSE]
}

write_run_summary <- function(ctx) {
  plots <- build_plots(ctx)
  manifest <- read_manifest(ctx)
  validation <- read_csv(ctx, "metrics", "validation_model_comparison.csv")
  test <- read_csv(ctx, "metrics", "test_model_comparison.csv")
  reference <- read_csv(ctx, "metrics", "strongest_baseline_selection.csv")$model[1L]
  failures <- read_csv(ctx, "audit", "candidate_failures.csv")
  diag <- read_csv(ctx, "diagnostics", "selected_model_diagnostics.csv")
  intervals <- read_csv(ctx, "metrics", "prediction_interval_coverage.csv")
  test_all <- test[test$subset == "all", ]
  test_all <- test_all[order(test_all$RMSE), ]
  test_operating <- test[test$subset == "operating", ]
  test_operating <- test_operating[order(test_operating$RMSE), ]
  validation_table <- paired_scope_table(validation, "model", c("n", "RMSE", "MAE", "MASE168"), "RMSE")
  test_table <- paired_scope_table(test, "model", c("n", "RMSE", "MAE", "MASE168", "bias"), "RMSE")
  interval_table <- paired_scope_table(intervals, c("model", "level"), c("coverage", "mean_width", "winkler_score"))
  val_days <- phase_days(ctx, "validation")
  test_days <- phase_days(ctx, "test")
  available_plots <- plots$file
  highlights <- intersect(c("test_comparison.png", "stronger_baselines.png", "test_typical_week.png",
                             "interval_coverage.png", "future_24h.png"), available_plots)
  origin_note <- if (manifest$source == "historical_v2_snapshot") {
    "Stored historical model and prediction artifacts. Visualizations and independent checks were generated without a new training run."
  } else "Model and prediction artifacts produced by this pipeline run."
  lines <- c(
    paste("# Run summary:", ctx$run_id), "",
    paste("- Profile:", ctx$config$profile),
    paste("- Source:", manifest$source),
    paste("- Validation:", min(val_days), "to", max(val_days), "(Seoul time)"),
    paste("- Historical test:", min(test_days), "to", max(test_days), "(Seoul time)"),
    paste("- Validation-selected reference:", reference),
    paste("- Candidate failures:", nrow(failures)), "", origin_note, "",
    "## Validation", "", markdown_table(validation_table), "",
    "## Historical test", "", markdown_table(test_table), "",
    sprintf("Lowest all-hours test RMSE: **%s (%.3f)**. All models and baselines use the same forecast origins.",
            test_all$model[1], test_all$RMSE[1]),
    if (nrow(test_operating)) sprintf("Lowest retrospective operating-hours test RMSE: **%s (%.3f)**.",
                                      test_operating$model[1], test_operating$RMSE[1]), "",
    "## Diagnostics", "",
    sprintf("- %d ARIMA-family Ljung-Box checks have p < 0.05. Engineering checks do not establish statistical adequacy.",
            sum(diag$p_value < .05)),
    "- Unknown service closures remain in the primary evaluation. Operating-only metrics are retrospective.",
    "- Weather features use observed lagged values; no future measured weather or operating status enters predictions.",
    "- This snapshot contains one year of observations. The historical test has been inspected before and is not a fresh blind test.",
    "- The day-ahead forecast for December 1, 2018 has no observed target in this dataset.", "",
    markdown_table(interval_table), "",
    "## Artifacts", "",
    "- [Validation metrics](../metrics/validation_model_comparison.csv)",
    "- [Test metrics](../metrics/test_model_comparison.csv)",
    "- [Test predictions](../predictions/test_predictions.csv)",
    "- [Next-day forecasts](../predictions/future_24h_forecasts.csv)",
    "- [Model diagnostics](../diagnostics/selected_model_diagnostics.csv)",
    "- [Candidate failures](../audit/candidate_failures.csv)",
    "- [Quality checks](../audit/validation_summary.md) (generated by the audit stage)",
    "- [Plot inventory](../plots/plot_manifest.csv)",
    "- [Run metadata](../metadata/run_manifest.json)", "",
    "## Selected plots", "",
    vapply(highlights, function(file) {
      paste0("![", plots$caption[match(file, plots$file)], "](../plots/", file, ")")
    }, character(1)), "")
  write_text(ctx, "reports", "run_summary.md", lines)
  message("Run summary and ", nrow(plots), " plots written.")
  invisible(plots)
}
