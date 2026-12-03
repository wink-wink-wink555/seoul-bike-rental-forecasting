new_arima_engine <- function(ctx, data) {
  cfg <- ctx$config
  signature <- fingerprint(list(
    data = unname(tools::md5sum(artifact_path(ctx, "data", "seoul_hourly.csv"))),
    protocol = cfg$protocol, specs = cfg$arima, timeout = cfg$runtime$arima_timeout_seconds,
    code = code_fingerprint(ctx$root, c("arima_models.R", "feature_engineering.R",
                                        "backtesting.R", "data_validation.R", "artifact_store.R")),
    environment = ctx$environment_hash))
  list(data = data, protocol = cfg$protocol, timeout = cfg$runtime$arima_timeout_seconds,
       signature = signature, cache_enabled = cfg$runtime$cache_enabled,
       cache_dir = file.path(ctx$artifact_root, "cache", "arima", signature))
}

spec_to_row <- function(s) {
  data.frame(id = s$id, family = s$family, nonseasonal_p = s$order[1],
             nonseasonal_d = s$order[2], nonseasonal_q = s$order[3],
             seasonal_p = s$seasonal[1], seasonal_d = s$seasonal[2], seasonal_q = s$seasonal[3],
             period = ifelse(any(s$seasonal > 0), 24, 1), transform = s$transform,
             window_days = s$window, daily_k = s$K,
             weekly_k = ifelse(s$calendar == "none", 0, s$weekly_K),
             weather_lag24 = s$weather, weekend_interactions = s$weekend_interactions,
             calendar = s$calendar)
}

training_indices <- function(origin, spec) {
  first <- if (spec$window > 0L) max(1L, origin - spec$window * 24L + 1L) else 1L
  if (spec$weather) first <- max(first, 25L)
  seq.int(first, origin)
}

fit_arima <- function(engine, origin, spec) {
  name <- file.path("fits", paste0(spec$id, "_", origin, ".rds"))
  cached <- read_cache(engine, name)
  if (!is.null(cached) && identical(cached$hash, engine$signature)) return(cached)
  data <- engine$data
  ii <- training_indices(origin, spec)
  y <- data$count[ii]
  if (spec$transform == "log1p") y <- log1p(y)
  xr <- design_matrix(data, ii, spec, engine$protocol)
  dropped <- kept <- character()
  if (!is.null(xr)) {
    dx <- differenced_xreg(xr, spec)
    varying <- apply(dx, 2, function(v) diff(range(v)) > 1e-10)
    dropped <- colnames(xr)[!varying]
    xr <- xr[, varying, drop = FALSE]
    dx <- dx[, varying, drop = FALSE]
    if (ncol(xr) > 0L) {
      # Differencing can make otherwise distinct calendar columns unidentifiable.
      qr_x <- qr(cbind(intercept = 1, dx), tol = 1e-8)
      retained <- sort(qr_x$pivot[seq_len(qr_x$rank)])
      keep <- seq_len(ncol(xr)) %in% (retained - 1L)
      dropped <- c(dropped, colnames(xr)[!keep])
      xr <- xr[, keep, drop = FALSE]
    }
    kept <- colnames(xr)
    if (!ncol(xr)) xr <- NULL
  }
  warnings <- character()
  fit_once <- function(method) {
    withCallingHandlers(forecast::Arima(
      y, order = spec$order,
      seasonal = list(order = spec$seasonal, period = if (any(spec$seasonal > 0)) 24 else 1),
      xreg = xr, include.mean = sum(spec$order[2], spec$seasonal[2]) == 0,
      include.drift = FALSE, method = method, optim.control = list(maxit = 300)),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
  }
  valid_fit <- function(z) {
    !inherits(z, "error") && (is.null(z$code) || z$code == 0) &&
      all(is.finite(coef(z))) && all(is.finite(diag(z$var.coef))) && all(diag(z$var.coef) > 0)
  }
  setTimeLimit(elapsed = engine$timeout, transient = TRUE)
  on.exit(setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE), add = TRUE)
  fit <- tryCatch(fit_once("ML"), error = function(e) e)
  method <- "ML"
  if (!valid_fit(fit)) {
    fit <- fit_once("CSS-ML")
    method <- "CSS-ML retry"
  }
  if (!valid_fit(fit)) stop("Nonconverged or invalid covariance: ", spec$id)
  fit$call$xreg <- xr
  out <- list(fit = fit, start = min(ii), origin = origin, warnings = warnings,
              kept_columns = kept, dropped_columns = dropped, hash = engine$signature,
              spec_id = spec$id, estimation = method)
  write_cache(engine, name, out)
  out
}

predict_arima <- function(engine, origin, spec, fitted) {
  data <- engine$data
  ii <- seq.int(fitted$start, origin)
  xr <- design_matrix(data, ii, spec, engine$protocol)
  if (!is.null(xr)) {
    xr <- if (length(fitted$kept_columns)) xr[, fitted$kept_columns, drop = FALSE] else NULL
  }
  if (origin == fitted$origin) {
    fit <- fitted$fit
  } else {
    yy <- data$count[ii]
    if (spec$transform == "log1p") yy <- log1p(yy)
    fit <- forecast::Arima(yy, model = fitted$fit, xreg = xr)
  }
  fit$call$xreg <- xr
  future <- origin + seq_len(engine$protocol$horizon)
  if (spec$weather) stopifnot(max(future - 24L) <= origin)
  fx <- design_matrix(data, future, spec, engine$protocol)
  if (!is.null(fx)) {
    fx <- if (length(fitted$kept_columns)) fx[, fitted$kept_columns, drop = FALSE] else NULL
  }
  fc <- forecast::forecast(fit, h = engine$protocol$horizon, xreg = fx, level = c(80, 95))
  mu <- as.numeric(fc$mean)
  lo80 <- as.numeric(fc$lower[, 1])
  hi80 <- as.numeric(fc$upper[, 1])
  lo95 <- as.numeric(fc$lower[, 2])
  hi95 <- as.numeric(fc$upper[, 2])
  if (spec$transform == "log1p") {
    variance <- ((hi95 - lo95) / (2 * qnorm(.975)))^2
    mu <- exp(mu + variance / 2) - 1
    lo80 <- expm1(lo80)
    hi80 <- expm1(hi80)
    lo95 <- expm1(lo95)
    hi95 <- expm1(hi95)
  }
  z <- data.frame(index = future, prediction = pmax(0, mu), lo80 = pmax(0, lo80),
                  hi80 = pmax(0, hi80), lo95 = pmax(0, lo95), hi95 = pmax(0, hi95))
  stopifnot(all(is.finite(as.matrix(z))), all(z$lo95 <= z$lo80),
            all(z$lo80 <= z$hi80), all(z$hi80 <= z$hi95))
  z
}

diagnose_arima <- function(object, spec, model = spec$family) {
  rr <- as.numeric(residuals(object$fit))
  burn <- spec$order[2] + 24L * spec$seasonal[2]
  if (burn > 0L) rr <- rr[-seq_len(burn)]
  fitdf <- sum(spec$order[c(1, 3)], spec$seasonal[c(1, 3)])
  ac <- as.numeric(acf(rr, lag.max = 336, plot = FALSE)$acf)[-1L]
  do.call(rbind, lapply(c(24L, 48L, 168L, 336L), function(lag) {
    lb <- Box.test(rr, lag = lag, type = "Ljung-Box", fitdf = fitdf)
    data.frame(model = model, candidate = spec$id, training_n = length(rr),
               transform = spec$transform, lag = lag, fitdf = fitdf,
               statistic = unname(lb$statistic),
               p_value = pchisq(unname(lb$statistic), df = lag - fitdf, lower.tail = FALSE),
               residual_mean = mean(rr), residual_sd = sd(rr), AICc = object$fit$aicc,
               acf10 = ac[10], acf24 = ac[24], acf168 = ac[168], max_abs_acf = max(abs(ac)))
  }))
}
