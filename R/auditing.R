near <- function(x, y, tolerance = 1e-8) {
  isTRUE(all.equal(as.numeric(x), as.numeric(y), tolerance = tolerance, check.attributes = FALSE))
}

expected_indices <- function(data, days) which(data$date %in% days)

audit_model_objects <- function(ctx) {
  specs <- read_rds(ctx, "models", "selected_arima_specs.rds")
  parameters <- read_csv(ctx, "diagnostics", "selected_model_parameters.csv")
  diagnostics <- read_csv(ctx, "diagnostics", "selected_model_diagnostics.csv")
  rows <- list()
  for (name in names(specs)) {
    s <- specs[[name]]
    object <- read_rds(ctx, "models", model_filename(name, "pretest"))
    ord <- object$fit$arma[c(1, 6, 2, 3, 7, 4)]
    co <- coef(object$fit)
    pp <- parameters[parameters$model == name, ]
    rr <- as.numeric(residuals(object$fit))
    burn <- s$order[2] + 24L * s$seasonal[2]
    if (burn > 0L) rr <- rr[-seq_len(burn)]
    dg <- diagnostics[diagnostics$model == name, ]
    lb_ok <- nrow(dg) == 4L && all(vapply(seq_len(nrow(dg)), function(j) {
      lb <- Box.test(rr, lag = dg$lag[j], type = "Ljung-Box", fitdf = dg$fitdf[j])
      expected_p <- pchisq(unname(lb$statistic), df = dg$lag[j] - dg$fitdf[j], lower.tail = FALSE)
      abs(unname(lb$statistic) - dg$statistic[j]) < 1e-7 &&
        abs(expected_p - dg$p_value[j]) < 1e-10
    }, logical(1)))
    rows[[name]] <- data.frame(
      check = paste(name, c("orders", "parameters", "Ljung-Box diagnostics", "finite positive covariance")),
      passed = c(identical(as.integer(ord[1:3]), as.integer(s$order)) &&
                   identical(as.integer(ord[4:6]), as.integer(s$seasonal)),
                 identical(names(co), pp$parameter) && max(abs(as.numeric(co) - pp$estimate)) < 1e-9,
                 lb_ok,
                 all(is.finite(diag(object$fit$var.coef))) && all(diag(object$fit$var.coef) > 0)))
  }
  result <- do.call(rbind, rows)
  write_csv(ctx, "audit", "r_model_validation.csv", result)
  result
}

audit_scores <- function(predictions, scores, scale) {
  expected <- unlist(lapply(split(predictions, predictions$model), function(g) {
    paste(g$model[1L], c("all", if (any(g$operating == 1L)) "operating"))
  }))
  keys <- paste(scores$model, scores$subset)
  if (anyDuplicated(keys) || !setequal(keys, expected)) return(FALSE)
  all(vapply(seq_len(nrow(scores)), function(i) {
    q <- predictions[predictions$model == scores$model[i], ]
    if (scores$subset[i] == "operating") q <- q[q$operating == 1, ]
    e <- q$actual - q$prediction
    den <- abs(q$actual) + abs(q$prediction)
    sm <- ifelse(den == 0, 0, 200 * abs(e) / den)
    expected <- c(nrow(q), mean(abs(e)), sqrt(mean(e^2)), mean(sm), mean(abs(e)) / scale,
                  mean(q$prediction - q$actual))
    near(unlist(scores[i, c("n", "MAE", "RMSE", "sMAPE", "MASE168", "bias")]), expected)
  }, logical(1)))
}

audit_candidate_scores <- function(predictions, scores, scale) {
  if (!setequal(predictions$candidate, scores$candidate)) return(FALSE)
  all(vapply(unique(scores$candidate), function(id) {
    audit_scores(predictions[predictions$candidate == id, ], scores[scores$candidate == id, ], scale)
  }, logical(1)))
}

audit_rf_first_day <- function(ctx, d, predictions) {
  saved <- read_rds(ctx, "models", model_filename("RandomForest", "pretest"))
  day <- ctx$config$protocol$test_start
  origin <- max(which(d$date < day))
  targets <- origin + 1:24
  y <- d$count
  weekday <- d$weekday[targets[1]]
  x <- data.frame(row.names = seq_len(24))
  for (col in saved$columns) {
    v <- switch(col, hour = 0:23, weekday = rep(weekday, 24),
                weekend = rep(as.integer(weekday >= 6), 24), holiday = d$holiday_flag[targets],
                hour_sin = sin(2 * pi * (0:23) / 24), hour_cos = cos(2 * pi * (0:23) / 24),
                last_observed_count = rep(y[origin], 24), NULL)
    if (is.null(v) && grepl("^count_lag", col)) v <- y[targets - as.integer(sub("^count_lag", "", col))]
    if (is.null(v) && col == "same_hour_7day_mean") {
      v <- rowMeans(vapply(1:7, function(k) y[targets - 24L * k], numeric(24)))
    }
    if (is.null(v) && grepl("^past", col)) {
      window <- as.integer(sub("^past([0-9]+)_.*$", "\\1", col))
      z <- y[(origin - window + 1L):origin]
      v <- rep(if (grepl("_mean$", col)) mean(z) else sqrt(mean((z - mean(z))^2)), 24)
    }
    if (is.null(v) && grepl("^yesterday_hour_", col)) {
      v <- rep(y[origin - 23L + as.integer(sub("^yesterday_hour_", "", col))], 24)
    }
    if (is.null(v) && grepl("_lag24$", col)) v <- d[[sub("_lag24$", "", col)]][targets - 24L]
    if (is.null(v)) stop("Unknown forest feature: ", col)
    x[[col]] <- v
  }
  rp <- as.numeric(predict(saved$model, data = x[, saved$columns, drop = FALSE], num.threads = 1L)$predictions)
  if (saved$spec$transform == "log1p") rp <- expm1(rp)
  first <- predictions[predictions$model == "RandomForest" & predictions$forecast_day == as.character(day), ]
  first <- first[order(first$index), ]
  saved$backend == "R ranger" && saved$trained_before == as.character(day) && near(pmax(0, rp), first$prediction)
}

audit_png <- function(path, width, height, dpi) {
  if (!file.exists(path)) return(FALSE)
  con <- file(path, "rb")
  on.exit(close(con), add = TRUE)
  bytes <- readBin(con, "raw", n = 24L)
  if (length(bytes) != 24L) return(FALSE)
  be <- function(ii) sum(as.integer(bytes[ii]) * 256^(3:0))
  identical(as.integer(bytes[1:8]), c(137L, 80L, 78L, 71L, 13L, 10L, 26L, 10L)) &&
    abs(be(17:20) - width * dpi) <= 1 && abs(be(21:24) - height * dpi) <= 1
}

audit_arima_replay <- function(ctx, data, selected, test, future) {
  engine <- list(data = data, protocol = ctx$config$protocol)
  origin <- forecast_origin(data, ctx$config$protocol$test_start)
  columns <- c("prediction", "lo80", "hi80", "lo95", "hi95")
  do.call(rbind, lapply(names(selected), function(name) {
    spec <- selected[[name]]
    pretest <- read_rds(ctx, "models", model_filename(name, "pretest"))
    final <- read_rds(ctx, "models", model_filename(name, "final"))
    first <- test[test$model == name & test$origin_index == origin, ]
    first <- first[order(first$horizon), ]
    next_day <- future[future$model == name, ]
    next_day <- next_day[order(next_day$horizon), ]
    a <- predict_arima(engine, origin, spec, pretest)
    b <- predict_arima(engine, nrow(data), spec, final)
    data.frame(model = name, first_test_day = pretest$origin == origin &&
                 near(as.matrix(a[, columns]), as.matrix(first[, columns])),
               next_day = final$origin == nrow(data) &&
                 near(as.matrix(b[, columns]), as.matrix(next_day[, columns])))
  }))
}

benchmark_parity <- function(ctx, phase) {
  name <- paste0(phase, "_model_comparison.csv")
  reference <- utils::read.csv(file.path(ctx$root, "benchmarks", "historical_v2", name),
                               fileEncoding = "UTF-8", check.names = FALSE)
  current <- read_csv(ctx, "metrics", name)
  keys <- paste(reference$model, reference$subset)
  index <- match(keys, paste(current$model, current$subset))
  columns <- names(reference)[vapply(reference, is.numeric, logical(1))]
  !anyNA(index) && nrow(reference) == nrow(current) &&
    all(vapply(columns, function(column) near(reference[[column]], current[[column]][index]), logical(1)))
}

benchmark_deltas <- function(ctx) {
  do.call(rbind, lapply(c("validation", "test"), function(phase) {
    name <- paste0(phase, "_model_comparison.csv")
    reference <- utils::read.csv(file.path(ctx$root, "benchmarks", "historical_v2", name),
                                 fileEncoding = "UTF-8", check.names = FALSE)
    current <- read_csv(ctx, "metrics", name)
    reference <- reference[reference$subset == "all", c("model", "RMSE", "MAE")]
    current <- current[current$subset == "all", c("model", "RMSE", "MAE")]
    result <- merge(reference, current, by = "model", suffixes = c("_historical", "_run"), all = TRUE)
    result$phase <- phase
    result$RMSE_delta <- result$RMSE_run - result$RMSE_historical
    result$MAE_delta <- result$MAE_run - result$MAE_historical
    result
  }))
}

run_audit <- function(ctx) {
  rows <- list()
  check <- function(name, ok, evidence = "") {
    rows[[length(rows) + 1L]] <<- data.frame(check = name, passed = isTRUE(ok), evidence = as.character(evidence))
  }
  tryCatch({
    cfg <- ctx$config
    protocol <- cfg$protocol
    full <- cfg$profile == "full"
    d <- read_hourly(ctx)
    y <- d$count
    raw <- utils::read.csv(raw_file(ctx), fileEncoding = "latin1", check.names = FALSE)
    raw_time <- as.POSIXct(paste(as.Date(raw$Date, "%d/%m/%Y"), sprintf("%02d:00:00", raw$Hour)),
                           tz = protocol$timezone)
    check("Frozen official CSV checksum", tolower(unname(tools::md5sum(raw_file(ctx)))) == official_md5)
    check("Cleaned timestamps and target match source rows",
          nrow(d) == 8760 && near(raw_time, d$timestamp) && near(y, raw[["Rented Bike Count"]]))
    check("Complete, unique hourly axis", !anyNA(d) && !anyDuplicated(d$timestamp) && all(diff(as.numeric(d$timestamp)) == 3600))
    check("Structural zeros retained and aligned with closures",
          sum(y == 0) == 295L && all((y == 0) == (d$operating == 0)))
    partition_n <- c(sum(d$date <= protocol$initial_end),
                     sum(d$date >= protocol$validation_start & d$date <= protocol$validation_end),
                     sum(d$date >= protocol$test_start & d$date <= protocol$test_end))
    check("Chronological split sizes", identical(as.integer(table(factor(
      d$split, levels = c("initial_training", "validation", "test")))), as.integer(partition_n)))
    selected <- read_rds(ctx, "models", "selected_arima_specs.rds")
    expected_models <- c(baseline_ids, names(selected), "RandomForest")
    for (phase in c("validation", "test")) {
      days <- phase_days(ctx, phase)
      pred <- read_csv(ctx, "predictions", if (phase == "validation") "validation_predictions_selected.csv" else "test_predictions.csv")
      scores <- read_csv(ctx, "metrics", paste0(phase, "_model_comparison.csv"))
      expected <- expected_indices(d, days)
      training_end <- min(expected) - 1L
      check(paste(phase, "shared forecast coverage"),
            setequal(unique(pred$model), expected_models) &&
              all(vapply(split(pred, pred$model), function(g) identical(sort(g$index), expected), logical(1))),
            paste(length(expected), "hours per model"))
      check(paste(phase, "targets and operating labels match source"),
            near(pred$actual, y[pred$index]) && near(pred$operating, d$operating[pred$index]))
      check(paste(phase, "horizons, origins and timestamps"),
            all(pred$index - pred$origin_index == pred$horizon) && all(pred$horizon %in% 1:24) &&
              all(pred$origin_index %% 24 == 0) &&
              all(pred$timestamp == format(d$timestamp[pred$index], "%Y-%m-%d %H:%M:%S", tz = protocol$timezone)))
      check(paste(phase, "finite nonnegative forecasts"), all(is.finite(pred$prediction)) && all(pred$prediction >= 0))
      scale <- mean(abs(y[169:training_end] - y[seq_len(training_end - 168L)]))
      check(paste(phase, "independently recomputed metrics"), audit_scores(pred, scores, scale),
            paste("MASE denominator", format(scale, digits = 12)))
      for (lag in c(24L, 168L)) {
        q <- pred[pred$model == paste0("Naive", lag), ]
        check(paste(phase, "seasonal naive", lag), near(q$prediction, y[q$index - lag]))
      }
      for (model in c("Mean7", "Median7", "DayTypeMean28")) {
        q <- pred[pred$model == model, ]
        value <- vapply(q$index, function(target) {
          prior <- target - 24L * seq_len(if (model == "DayTypeMean28") 28L else 7L)
          if (model == "DayTypeMean28") prior <- prior[d$weekend[prior] == d$weekend[target]]
          if (model == "Median7") median(y[prior]) else mean(y[prior])
        }, numeric(1))
        check(paste(phase, "independently recomputed", model), near(value, q$prediction))
      }
    }
    pred <- read_csv(ctx, "predictions", "test_predictions.csv")
    ci <- read_csv(ctx, "metrics", "prediction_interval_coverage.csv")
    ok <- all(vapply(seq_len(nrow(ci)), function(i) {
      r <- ci[i, ]
      q <- pred[pred$model == r$model, ]
      if (r$subset == "operating") q <- q[q$operating == 1, ]
      low <- q[[paste0("lo", r$level)]]
      high <- q[[paste0("hi", r$level)]]
      alpha <- 1 - r$level / 100
      covered <- q$actual >= low & q$actual <= high
      winkler <- high - low + 2 / alpha * (low - q$actual) * (q$actual < low) +
        2 / alpha * (q$actual - high) * (q$actual > high)
      near(unlist(r[, c("n", "covered_n", "coverage", "mean_width", "winkler_score")]),
           c(nrow(q), sum(covered), mean(covered), mean(high - low), mean(winkler)))
    }, logical(1)))
    check("Independently recomputed interval coverage, width and Winkler scores", nrow(ci) > 0L && ok)
    q <- pred[!is.na(pred$lo80), ]
    check("Finite, nonnegative and nested intervals", nrow(q) > 0L &&
            all(is.finite(as.matrix(q[, c("lo80", "hi80", "lo95", "hi95")]))) &&
            all(q$lo95 >= 0 & q$lo95 <= q$lo80 & q$lo80 <= q$hi80 & q$hi80 <= q$hi95))

    specs <- read_csv(ctx, "models", "selected_arima_specifications.csv")
    vm <- read_csv(ctx, "metrics", "arima_validation_metrics.csv")
    vm <- vm[vm$subset == "all", ]
    check("ARIMA-family selection uses validation RMSE and MAE tie-break",
          all(vapply(seq_len(nrow(specs)), function(i) {
            g <- vm[vm$model == specs$family[i], ]
            nrow(g) > 0L && specs$id[i] == g$candidate[order(g$RMSE, g$MAE)][1]
          }, logical(1))))
    vd <- phase_days(ctx, "validation")
    td <- phase_days(ctx, "test")
    wanted_weekdays <- unique(as.integer(format(vd, "%u")))
    coverage_ok <- function(w) {
      all(vapply(split(w, w$candidate), function(g) {
        setequal(g$weekday, wanted_weekdays) && sum(g$forecast_days) == length(vd) && sum(g$hours) == 24L * length(vd)
      }, logical(1)))
    }
    wc <- read_csv(ctx, "diagnostics", "arima_validation_weekday_coverage.csv")
    check("Every completed ARIMA candidate covers the entire validation period",
          setequal(wc$candidate, vm$candidate) && coverage_ok(wc))
    registry <- read_csv(ctx, "models", "arima_candidate_specifications.csv")
    failed <- read_csv(ctx, "audit", "candidate_failures.csv")
    arima_failed <- failed$candidate[failed$candidate %in% registry$id]
    check("All registered ARIMA candidates completed or have a failure record",
          setequal(registry$id, union(vm$candidate, arima_failed)) &&
            !length(intersect(vm$candidate, arima_failed)) && all(nzchar(failed$reason)))
    check("Configured ARIMA candidates match run registry", setequal(registry$id, names(cfg$arima)))
    ap <- read_csv(ctx, "predictions", "arima_validation_predictions.csv")
    val_hours <- expected_indices(d, vd)
    check("Completed ARIMA candidate predictions align with validation targets",
          all(vapply(split(ap, ap$candidate), function(g) identical(sort(g$index), val_hours), logical(1))) &&
            near(ap$actual, y[ap$index]) && all(ap$index - ap$origin_index == ap$horizon))
    validation_scale <- mean(abs(y[169:(min(val_hours) - 1L)] -
                                   y[seq_len(min(val_hours) - 169L)]))
    check("All ARIMA candidate metrics independently recomputed",
          audit_candidate_scores(ap, read_csv(ctx, "metrics", "arima_validation_metrics.csv"), validation_scale))
    rf <- read_json(ctx, "models", "selected_rf_specification.json")
    rm <- read_csv(ctx, "metrics", "rf_validation_metrics.csv")
    rm <- rm[rm$subset == "all", ]
    check("Random forest selection uses complete validation only",
          rf$id == rm$candidate[order(rm$RMSE, rm$MAE)][1L] && !rf$test_used_for_selection && rf$backend == "R ranger")
    rw <- read_csv(ctx, "diagnostics", "rf_validation_weekday_coverage.csv")
    rf_failed <- failed$candidate[failed$candidate %in% names(cfg$random_forest)]
    check("Random forest candidate coverage and failure accounting",
          setequal(names(cfg$random_forest), union(rm$candidate, rf_failed)) &&
            setequal(rw$candidate, rm$candidate) && coverage_ok(rw))
    rp <- read_csv(ctx, "predictions", "rf_validation_predictions.csv")
    check("Random forest candidate forecasts cover shared validation targets",
          all(vapply(split(rp, rp$candidate), function(g) identical(sort(g$index), val_hours), logical(1))) &&
            near(rp$actual, y[rp$index]))
    check("All random forest candidate metrics independently recomputed",
          audit_candidate_scores(rp, read_csv(ctx, "metrics", "rf_validation_metrics.csv"), validation_scale))

    refit_arima <- read_csv(ctx, "audit", "validation_refit_log.csv")
    refit_rf <- read_csv(ctx, "audit", "rf_validation_refit_log.csv")
    wanted <- function(days) as.character(days[days == days[1] | as.integer(format(days, "%u")) == protocol$refit_weekday])
    schedules <- c(split(refit_arima, refit_arima$candidate), split(refit_rf, refit_rf$candidate))
    check("Validation refits follow initial fit and fixed weekly schedule",
          all(vapply(schedules, function(g) g$candidate[1] %in% failed$candidate ||
                       setequal(g$forecast_day, wanted(vd)), logical(1))))
    check("Fixed random forest tree count", all(refit_rf$trees == cfg$runtime$rf_trees) && rf$trees == cfg$runtime$rf_trees)
    audit <- read_csv(ctx, "audit", "rf_feature_time_audit.csv")
    check("Random forest feature sources do not exceed forecast origin",
          all(audit$max_source_index <= audit$origin_index) && all(audit$index - 24L <= audit$origin_index))
    check("Random forest excludes future measured weather and operating flags",
          !any(c("actual", "count", "operating", "functioning_day", "temperature", "rainfall",
                 "humidity", "wind_speed", "solar_radiation") %in% rf$feature_columns))
    ba <- read_csv(ctx, "audit", "baseline_source_time_audit.csv")
    check("All baseline source times precede the forecast target",
          nrow(ba) == length(baseline_ids) * 24L * (length(vd) + length(td)) &&
            all(ba$max_source_index <= ba$origin_index) && all(ba$min_source_index >= 1L))
    bs <- read_csv(ctx, "metrics", "baseline_validation_comparison.csv")
    selected_base <- read_csv(ctx, "metrics", "strongest_baseline_selection.csv")$model[1L]
    check("Reference baseline selected from validation", selected_base == bs$model[order(bs$RMSE, bs$MAE)][1L])
    check("Saved random forest independently reproduces first test day",
          audit_rf_first_day(ctx, d, pred))
    tr <- read_csv(ctx, "audit", "test_arima_refit_log.csv")
    rr <- read_csv(ctx, "audit", "rf_test_refit_log.csv")
    check("Test fits use the same weekly refit schedule",
          all(vapply(c(split(tr, tr$candidate), split(rr, rr$candidate)),
                     function(g) setequal(g$forecast_day, wanted(td)), logical(1))))
    check("ARIMA test training never extends past forecast origin",
          all(tr$training_end_index == vapply(as.Date(tr$forecast_day), function(day) {
            max(which(d$date < as.Date(day, origin = "1970-01-01")))
          }, integer(1))))
    f <- read_csv(ctx, "predictions", "future_24h_forecasts.csv")
    expected_times <- format(seq(max(d$timestamp) + 3600, by = "hour", length.out = 24L),
                             "%Y-%m-%d %H:%M:%S", tz = protocol$timezone)
    check("Historical next-day forecast is aligned for every selected model",
          nrow(f) == 24L * (length(selected) + 1L) &&
            setequal(f$model, c(names(selected), "RandomForest")) &&
            all(vapply(split(f, f$model), function(g) identical(g$timestamp, expected_times) &&
                         identical(g$horizon, 1:24), logical(1))))
    check("Finite nonnegative next-day forecasts", all(is.finite(f$prediction)) && all(f$prediction >= 0))
    replay <- audit_arima_replay(ctx, d, selected, pred, f)
    write_csv(ctx, "audit", "arima_forecast_replay.csv", replay)
    check("Saved ARIMA-family models reproduce first test day and final forecast",
          all(replay$first_test_day) && all(replay$next_day), paste(nrow(replay), "families"))
    saved_forest <- read_rds(ctx, "models", model_filename("RandomForest", "final"))
    forest_future <- predict_rf(saved_forest, rf_features(d, max(d$date) + 1L, protocol))
    forest_rows <- f[f$model == "RandomForest", ]
    check("Saved final random forest reproduces next-day forecast",
          saved_forest$trained_before == as.character(max(d$date) + 1L) &&
            near(forest_future, forest_rows$prediction[order(forest_rows$horizon)]))
    ac <- read_csv(ctx, "diagnostics", "acf_pacf_training.csv")
    check("ACF and PACF use aligned hourly lags",
          all(vapply(split(ac, ac$series), function(g) {
            a <- g[g$function_type == "ACF", ]
            b <- g[g$function_type == "PACF", ]
            identical(a$lag, 1:336) && identical(b$lag, 1:336) && abs(a$value[1] - b$value[1]) < 1e-10
          }, logical(1))))

    if (file.exists(artifact_path(ctx, "plots", "plot_manifest.csv"))) {
      fm <- read_csv(ctx, "plots", "plot_manifest.csv")
      check("Plot inventory and PNG dimensions",
            (!is_historical_protocol(ctx) || nrow(fm) == 33L) && nrow(fm) > 0L &&
              all(vapply(seq_len(nrow(fm)), function(i) {
                audit_png(artifact_path(ctx, "plots", fm$file[i]), fm$width_inches[i], fm$height_inches[i], fm$dpi[i])
              }, logical(1))), paste(nrow(fm), "plots"))
      check("Unique plot names and readable captions",
            !anyDuplicated(fm$file) && all(nzchar(fm$caption)) && !any(grepl("\\?{3,}", fm$caption)))
      summary_path <- artifact_path(ctx, "reports", "run_summary.md")
      doc <- paste(readLines(summary_path, encoding = "UTF-8"), collapse = "\n")
      scores <- read_csv(ctx, "metrics", "test_model_comparison.csv")
      check("Run summary uses actual test RMSE and MAE values for both scopes",
            all(vapply(c("All-hours RMSE", "Operating-hours RMSE", "All-hours MAE", "Operating-hours MAE"),
                       function(label) grepl(label, doc, fixed = TRUE), logical(1))) &&
              all(vapply(c(scores$RMSE, scores$MAE), function(v) {
                label <- if (v == floor(v)) as.character(v) else sprintf("%.3f", v)
                grepl(label, doc, fixed = TRUE)
              }, logical(1))))
      check("Run summary discloses closure, weather and sample limitations",
            all(vapply(c("closures", "one year", "no future measured weather", "Ljung-Box"),
                       function(t) grepl(t, doc, fixed = TRUE), logical(1))))
      check("Previously inspected historical test is disclosed",
            grepl("not a fresh blind test", doc, fixed = TRUE) && rf$test_previously_inspected)
      link_matches <- regmatches(doc, gregexpr("\\]\\([^)]*\\)", doc, perl = TRUE))[[1]]
      links <- sub("^\\]\\(", "", sub("\\)$", "", link_matches))
      links <- links[links != "../audit/validation_summary.md"]
      check("Run summary references existing artifacts",
            length(links) > 0L && all(file.exists(file.path(dirname(summary_path), links))))
    }
    source_files <- list.files(file.path(ctx$root, "R"), pattern = "\\.R$", full.names = TRUE)
    source_symbols <- unique(unlist(lapply(source_files, function(file) {
      all.names(parse(file, encoding = "UTF-8"), functions = TRUE)
    })))
    check("Model pipeline is implemented in R",
          !any(c("system", "system2", "shell", "reticulate") %in% source_symbols))
    objects <- audit_model_objects(ctx)
    check("RDS orders, coefficients, covariance and residual diagnostics", all(objects$passed),
          paste(nrow(objects), "model checks"))
    manifest <- read_manifest(ctx)
    if (is_historical_protocol(ctx)) {
      write_csv(ctx, "audit", "benchmark_delta.csv", benchmark_deltas(ctx))
    }
    if (identical(manifest$source, "historical_v2_snapshot")) {
      check("Stored historical validation scores match the frozen benchmark", benchmark_parity(ctx, "validation"))
      check("Stored historical test scores match the frozen benchmark", benchmark_parity(ctx, "test"))
    }
  }, error = function(e) check("Independent audit execution", FALSE, conditionMessage(e)))
  result <- do.call(rbind, rows)
  write_csv(ctx, "audit", "validation_checks.csv", result)
  passed <- all(result$passed)
  lines <- c("# Run quality checks", "", paste("Run:", ctx$run_id),
             paste("Status:", if (passed) "PASS" else "FAIL"),
             paste("Checked at:", utc_now()), "",
             "These checks cover data integrity, forecast origins, metric calculations, saved models and artifacts.",
             "Passing them does not establish statistical model adequacy.", "",
             "| Check | Result | Evidence |", "| --- | --- | --- |")
  for (i in seq_len(nrow(result))) {
    lines <- c(lines, paste0("| ", result$check[i], " | ", if (result$passed[i]) "PASS" else "FAIL",
                             " | ", gsub("|", "/", result$evidence[i], fixed = TRUE), " |"))
  }
  write_text(ctx, "audit", "validation_summary.md", lines)
  message("Independent quality checks: ", sum(result$passed), "/", nrow(result))
  if (!passed) stop("Quality checks failed; see ", artifact_path(ctx, "audit", "validation_summary.md"), call. = FALSE)
  invisible(result)
}
