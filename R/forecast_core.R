# Calculation functions are independent of Shiny sessions and file uploads.
# Forecast errors follow the course definition e(t) = F(t) - D(t), forecast minus actual.
# The shocks (residuals) of Box-Jenkins models are actual minus fitted, as in the course model equations.

pp_stop <- function(message) stop(message, call. = FALSE)

# Range wording for messages; an open side is left out rather than shown as Inf.
pp_bounds <- function(lower, upper) {
  shown <- function(x) format(x, big.mark = ",", scientific = if (abs(x) >= 1) FALSE else NA, digits = 15, trim = TRUE)
  if (is.finite(lower) && is.finite(upper)) sprintf(" between %s and %s", shown(lower), shown(upper))
  else if (is.finite(lower)) sprintf(" of at least %s", shown(lower))
  else if (is.finite(upper)) sprintf(" of at most %s", shown(upper))
  else ""
}

pp_integer <- function(x, label, lower = 1L, upper = Inf) {
  if (length(x) != 1L || !is.numeric(x) || !is.finite(x) || x != floor(x) ||
      x < lower || x > upper) {
    pp_stop(sprintf("%s must be an integer%s.", label, pp_bounds(lower, upper)))
  }
  as.integer(x)
}

pp_number <- function(x, label, lower = -Inf, upper = Inf) {
  if (length(x) != 1L || !is.numeric(x) || !is.finite(x) || x < lower || x > upper) {
    pp_stop(sprintf("%s must be a finite number%s.", label, pp_bounds(lower, upper)))
  }
  as.numeric(x)
}

pp_series <- function(y) {
  if (!is.numeric(y) || inherits(y, c("Date", "POSIXt")) || !length(y)) {
    pp_stop("Select a non-empty numeric target series.")
  }
  bad <- which(!is.finite(y))
  if (length(bad)) pp_stop(sprintf("Missing or non-finite target values at rows: %s. Correct the data before forecasting.",
                                  paste(head(bad, 12L), collapse = ", ")))
  as.numeric(y)
}

pp_metrics <- function(actual, fitted, evaluation = seq_along(actual)) {
  evaluation <- evaluation[evaluation >= 1L & evaluation <= length(actual)]
  idx <- evaluation[is.finite(actual[evaluation]) & is.finite(fitted[evaluation])]
  if (!length(idx)) return(list(mad = NA_real_, mse = NA_real_, mape = NA_real_,
                                count = 0L, periods = integer(), note = "No historical forecast errors are available."))
  errors <- fitted[idx] - actual[idx]
  has_zero <- any(actual[idx] == 0)
  list(mad = mean(abs(errors)), mse = mean(errors^2),
       mape = if (has_zero) NA_real_ else 100 * mean(abs(errors / actual[idx])),
       count = length(idx), periods = idx,
       note = if (has_zero) "MAPE is undefined because the evaluation period includes a zero actual value." else "")
}

pp_result <- function(method, y, fitted, next_forecast, parameters = list(),
                      evaluation = seq_along(y), accuracy_label = "Historical one-step accuracy",
                      details = list(), warnings = character(), ahead = list(type = "flat")) {
  if (length(fitted) != length(y) || length(next_forecast) != 1L || !is.finite(next_forecast)) {
    pp_stop("The selected model could not produce a finite next-period forecast.")
  }
  metrics <- pp_metrics(y, fitted, evaluation)
  if (all(y >= 0) && next_forecast < 0) warnings <- c(warnings,
    "The model produced a negative forecast for a non-negative series. The forecast has not been clipped; review the method and settings.")
  list(method = method, actual = y, fitted = as.numeric(fitted),
       forecast = as.numeric(next_forecast), errors = fitted - y,
       metrics = metrics, parameters = parameters, accuracy_label = accuracy_label,
       details = details, warnings = unique(c(warnings, metrics$note[nzchar(metrics$note)])),
       ahead = ahead)
}

# Forecasts F(t, t + tau), tau = 1..h, made at the last observation t. Each method keeps its own rule:
# flat (moving averages, simple exponential smoothing), level plus tau slopes (Holt), that line combined
# with the seasonal factor of period t + tau (Winters, decomposition, Quick and Dirty), or the fitted
# Box-Jenkins model. The first row is always the next-period forecast.
pp_ahead_max <- 60L

# Group choice, not a course rule: at least 12 periods (one year of months), then as many as the
# observations, and never more than 60.
pp_ahead_limit <- function(observations) as.integer(min(pp_ahead_max, max(12L, observations)))

# Periods that Compare methods can hide: at most a third of the observations, and never more than the methods can
# forecast. Hiding at least one period is always allowed. The page and the calculation use the same check.
pp_holdout_limit <- function(observations) as.integer(min(pp_ahead_max, max(1L, floor(observations / 3))))
pp_holdout <- function(value, observations) {
  limit <- pp_holdout_limit(observations)
  tryCatch(pp_integer(value, "Last periods to hide", 1L, limit), error = function(e) pp_stop(sprintf(
    "Last periods to hide must be a whole number from 1 to %d. The limit is a third of the %d observations and never more than %d.",
    limit, observations, pp_ahead_max)))
}

pp_ahead <- function(result, h) {
  h <- pp_integer(h, "Periods ahead", 1L, pp_ahead_max)
  tau <- seq_len(h)
  rule <- result$ahead
  if (is.null(rule) || identical(rule$type, "flat")) return(data.frame(Ahead = tau, Forecast = rep(result$forecast, h)))
  if (identical(rule$type, "model")) {
    predictions <- forecast::forecast(rule$model, h = h, level = 95)
    return(data.frame(Ahead = tau, Forecast = as.numeric(predictions$mean),
                      Lower_95 = as.numeric(predictions$lower[, 1]), Upper_95 = as.numeric(predictions$upper[, 1])))
  }
  base <- rule$level + tau * rule$slope
  if (identical(rule$type, "trend")) return(data.frame(Ahead = tau, Forecast = base))
  # Period t + tau uses factor ((last + tau - 1) mod N) + 1, the same indexing as the historical fit.
  factor <- rule$factors[((rule$last + tau - 1L) %% length(rule$factors)) + 1L]
  data.frame(Ahead = tau, Forecast = if (rule$combine == "additive") base + factor else base * factor)
}

# 95% prediction interval. Box-Jenkins models give their own. For the other methods the course estimate
# sigma_e = 1.25 MAD gives forecast +/- 1.96 x 1.25 x MAD, the formula Minitab prints for exponential smoothing.
pp_interval <- function(result, table) {
  if ("Lower_95" %in% names(table)) return(table)
  half <- 1.96 * 1.25 * result$metrics$mad
  table$Lower_95 <- table$Forecast - half
  table$Upper_95 <- table$Forecast + half
  table
}

pp_ma_fitted <- function(y, n) {
  fitted <- rep(NA_real_, length(y))
  if (length(y) > n) {
    for (t in seq.int(n + 1L, length(y))) fitted[t] <- mean(y[seq.int(t - n, t - 1L)])
  }
  fitted
}

pp_moving_average <- function(y, n = 3L, mode = "manual", search_max = NULL) {
  y <- pp_series(y)
  total <- length(y)
  if (!mode %in% c("manual", "auto")) pp_stop("Choose manual or automatic window selection.")
  search <- NULL
  if (mode == "auto") {
    if (total < 2L) pp_stop("Automatic N selection requires at least two observations.")
    if (is.null(search_max) || !length(search_max) || is.na(search_max)) search_max <- floor(total / 2L)
    upper <- pp_integer(search_max, "Search upper limit", 1L, total - 1L)
    evaluation <- seq.int(upper + 1L, total)
    # Window means come from running sums, so long series stay fast. Centring keeps the sums small.
    centre <- mean(y)
    running <- c(0, cumsum(y - centre))
    scores <- vapply(seq_len(upper), function(window) {
      fitted <- centre + (running[evaluation] - running[evaluation - window]) / window
      mean((y[evaluation] - fitted)^2)
    }, numeric(1))
    # The smallest N wins a tie; the tolerance only absorbs rounding in the running sums and follows the data's scale.
    rounding <- 1e-12 * mean((y - centre)^2) + (1e-12 * max(abs(y)))^2
    n <- which(scores <= min(scores) + rounding)[1L]
    search <- data.frame(N = seq_len(upper), MSE = scores,
                         Evaluation_start = upper + 1L, Evaluation_end = total)
    accuracy_label <- "N-selection backtest accuracy (not independent test accuracy)"
  } else {
    n <- pp_integer(n, "N", 1L, total)
    evaluation <- if (total > n) seq.int(n + 1L, total) else integer()
    accuracy_label <- "Historical one-step accuracy"
  }
  pp_result("Moving Average", y, pp_ma_fitted(y, n), mean(tail(y, n)),
            list(N = n, Selection = mode), evaluation, accuracy_label,
            details = list(search = search))
}

pp_wma_search_max <- 10L

# Weights that minimize the one-step MSE of an N-period weighted moving average over periods N+1..n,
# with non-negative weights that sum to 1 (most recent period first). Because the weights sum to 1,
# the error D_t - sum(w_i D_t-i) equals sum(w_i (D_t - D_t-i)), so the task is the shortest point in
# the convex hull of the columns (D_t - D_t-i). That convex problem attains its minimum on a support
# whose columns are affinely independent; on each support the weights solve a least-squares problem
# in the plane sum(w) = 1. Trying all 2^N - 1 supports and keeping the best non-negative solution is exact.
pp_best_weights <- function(y, n) {
  rows <- seq.int(n + 1L, length(y))
  lags <- vapply(seq_len(n), function(i) y[rows - i], numeric(length(rows)))
  differences <- matrix(y[rows], length(rows), n) - matrix(lags, length(rows), n)
  scale <- max(1, abs(differences))
  differences <- differences / scale
  best <- list(weights = c(1, rep(0, n - 1L)), sse = sum(differences[, 1L]^2), size = 1L)
  for (mask in seq_len(2L^n - 1L)) {
    support <- which(bitwAnd(mask, 2L^(seq_len(n) - 1L)) > 0L)
    k <- length(support)
    block <- differences[, support, drop = FALSE]
    centre <- rowMeans(block)
    weights <- rep(1 / k, k)
    if (k > 1L) {
      # Directions inside sum(w) = 1: an orthonormal basis of the vectors orthogonal to (1, ..., 1).
      basis <- qr.Q(qr(cbind(1, diag(k))))[, -1L, drop = FALSE][, seq_len(k - 1L), drop = FALSE]
      design <- block %*% basis
      decomposition <- qr(design, tol = 1e-10)
      if (decomposition$rank < k - 1L) next
      weights <- weights + as.numeric(basis %*% qr.coef(decomposition, -centre))
    }
    if (any(weights < -1e-10)) next
    weights <- pmax(weights, 0); weights <- weights / sum(weights)
    sse <- sum((block %*% weights)^2)
    if (sse < best$sse * (1 - 1e-12) || (sse <= best$sse * (1 + 1e-12) && k < best$size)) {
      best <- list(weights = replace(numeric(n), support, weights), sse = sse, size = k)
    }
  }
  best$weights
}

# Weights as text that can be typed back: each one is rounded down to the given decimals, and the units still missing
# from the sum of 1 go to the weights with the largest rest. A weight of 0 stays 0 and the order does not change.
pp_weight_text <- function(weights, digits = 6L) {
  exact <- weights * 10^digits
  units <- floor(exact)
  missing_units <- round(10^digits - sum(units))
  largest <- order(exact - units, decreasing = TRUE)[seq_len(max(0, missing_units))]
  units[largest] <- units[largest] + 1
  paste(vapply(units / 10^digits, formatC, character(1), format = "f", digits = digits, drop0trailing = TRUE), collapse = ", ")
}

pp_weighted_average <- function(y, n = 3L, weights = c(0.5, 0.3, 0.2), mode = "manual") {
  y <- pp_series(y)
  if (!mode %in% c("manual", "auto")) pp_stop("Choose manual weights or the minimum-MSE weight search.")
  if (mode == "auto") {
    n <- pp_integer(n, "N", 1L, pp_wma_search_max)
    if (length(y) <= n) pp_stop(sprintf("The weight search needs at least N + 1 = %d observations.", n + 1L))
    weights <- pp_best_weights(y, n)
  } else n <- pp_integer(n, "N", 1L, length(y))
  if (!is.numeric(weights) || length(weights) != n || any(!is.finite(weights)) ||
      any(weights < 0) || abs(sum(weights) - 1) > 1e-8) {
    pp_stop("Enter exactly N non-negative weights whose sum is 1, most recent period first.")
  }
  fitted <- rep(NA_real_, length(y))
  if (length(y) > n) for (t in seq.int(n + 1L, length(y))) {
    fitted[t] <- sum(weights * rev(y[seq.int(t - n, t - 1L)]))
  }
  # The calculation keeps the exact weights. The text can be typed into the weights box: six decimals that add up to 1.
  pp_result("Weighted Moving Average", y, fitted, sum(weights * rev(tail(y, n))),
            list(N = n, Weights_most_recent_first = if (mode == "auto") pp_weight_text(weights) else paste(weights, collapse = ", "),
                 Selection = if (mode == "auto") "Minimum MSE (weights >= 0, sum 1)" else "manual"),
            accuracy_label = if (mode == "auto") "Weight-fitting accuracy (not independent test accuracy)" else "Historical one-step accuracy",
            details = list(weights = weights))
}

pp_phases <- function(n, period, start_phase = 1L) {
  ((seq_len(n) + start_phase - 2L) %% period) + 1L
}

# fill_ends = TRUE follows the book and this year's slides: periods without a centred moving average take the
# nearest one for an odd season length and the mean of the two nearest for an even one. Every period then has a
# ratio. The seasonal start of Winters' method keeps the complete moving averages only.
pp_decomposition <- function(y, period, type = "multiplicative", start_phase = 1L, fill_ends = FALSE) {
  period <- pp_integer(period, "Season length", 2L)
  start_phase <- pp_integer(start_phase, "Starting season", 1L, period)
  if (length(y) < 2L * period) pp_stop(sprintf("Seasonal decomposition requires at least %d observations (two complete cycles).", 2L * period))
  if (!type %in% c("additive", "multiplicative")) pp_stop("Select additive or multiplicative seasonality.")
  if (type == "multiplicative" && any(y <= 0)) pp_stop("Multiplicative seasonality requires strictly positive observations. Choose Additive for this series.")
  decomposition <- stats::decompose(stats::ts(y, start = c(1L, start_phase), frequency = period), type = type)
  factors <- as.numeric(decomposition$figure)
  if (any(!is.finite(factors)) || (type == "multiplicative" && any(factors <= 0))) {
    pp_stop("The selected data do not provide usable seasonal components.")
  }
  trend <- as.numeric(decomposition$trend)
  if (fill_ends) {
    known <- which(is.finite(trend))
    width <- if (period %% 2L) 1L else 2L
    trend[seq_len(known[1L] - 1L)] <- mean(trend[utils::head(known, width)])
    trend[seq.int(max(known) + 1L, length(y))] <- mean(trend[utils::tail(known, width)])
    phase <- ((seq_along(y) - 1L) %% period) + 1L
    raw <- as.numeric(tapply(if (type == "additive") y - trend else y / trend, phase, mean))
    factors <- if (type == "additive") raw - mean(raw) else raw / mean(raw)
    if (any(!is.finite(factors)) || (type == "multiplicative" && any(factors <= 0))) {
      pp_stop("The selected data do not provide usable seasonal components.")
    }
  }
  # The factors are in observation order, beginning at the series start.
  component <- rep(factors, length.out = length(y))
  adjusted <- if (type == "additive") y - component else y / component
  list(factors = factors, component = component, adjusted = adjusted,
       trend = trend, remainder = if (!fill_ends) as.numeric(decomposition$random) else
         if (type == "additive") y - trend - component else y / (trend * component),
       period = period, start_phase = start_phase, type = type)
}

pp_regression <- function(values) {
  if (length(values) < 3L) pp_stop("Regression initialization requires at least three initialization observations.")
  time <- seq_along(values)
  model <- stats::lm(values ~ time)
  coefficients <- stats::coef(model)
  if (length(coefficients) != 2L || any(!is.finite(coefficients))) pp_stop("The initialization regression is not identifiable.")
  errors <- as.numeric(stats::residuals(model))
  notes <- "Linear trend is an approximation; inspect the initialization fit and residuals. Normality is not required just to compute an initial point estimate."
  lb <- NA_real_
  if (length(errors) >= 6L && stats::sd(errors) > 1e-10) {
    lag <- min(10L, floor(length(errors) / 3L))
    if (lag > 0L) lb <- stats::Box.test(errors, lag = lag, type = "Ljung-Box")$p.value
    if (is.finite(lb) && lb < 0.05) notes <- paste(notes, "Residual autocorrelation was detected; classical independent-error inference may be unreliable.")
  }
  list(level = unname(coefficients[1] + coefficients[2] * length(values)),
       slope = unname(coefficients[2]), intercept = unname(coefficients[1]),
       fitted = as.numeric(stats::fitted(model)), residuals = errors,
       r_squared = if (sum((values - mean(values))^2) > 1e-20)
         1 - sum(errors^2) / sum((values - mean(values))^2) else NA_real_,
       ljung_box_p = lb, note = notes)
}

pp_initialization <- function(y, method, mode, count, level = NA_real_, slope = NA_real_,
                              period = 1L, type = "additive", start_phase = 1L) {
  seasonal <- method == "winters"
  # Manual SES and Holt states may be given before the first observation (S0 and G0, count 0).
  minimum <- if (seasonal) 2L * period else if (mode == "regression") 3L else 0L
  # A series shorter than the minimum would otherwise produce an empty range such as "between 8 and 7".
  if (length(y) < minimum) pp_stop(if (seasonal)
    sprintf("Winters' method needs at least %d observations (two complete cycles of %d) for initialization; the series has %d.",
            minimum, period, length(y))
    else sprintf("Initialization by regression needs at least %d observations; the series has %d.", minimum, length(y)))
  count <- pp_integer(count, "Initialization observations", minimum, length(y))
  if (!mode %in% c("manual", "regression")) pp_stop("Choose manual or regression initialization.")
  initial <- y[seq_len(count)]
  decomposition <- if (seasonal) pp_decomposition(initial, period, type, start_phase) else NULL
  regression <- NULL
  if (mode == "regression") {
    regression <- pp_regression(if (seasonal) decomposition$adjusted else initial)
    level <- regression$level
    slope <- if (method == "ses") 0 else regression$slope
  } else {
    level <- pp_number(level, "Initial level")
    slope <- if (method == "ses") 0 else pp_number(slope, "Initial slope")
  }
  if (seasonal && type == "multiplicative" && level <= 0) pp_stop("The initial level must be positive for multiplicative Winters.")
  list(count = count, level = level, slope = slope, mode = mode,
       seasonal = if (seasonal) decomposition$factors else numeric(),
       regression = regression,
       initialization_data = if (seasonal) decomposition$adjusted else initial)
}

pp_smoothing_path <- function(y, method, initial, alpha, beta = 0, gamma = 0,
                              period = 1L, type = "additive") {
  n <- length(y)
  k <- initial$count
  level <- initial$level
  slope <- initial$slope
  seasonal <- initial$seasonal
  fitted <- rep(NA_real_, n)
  levels <- slopes <- rep(NA_real_, n)
  levels[k] <- level
  slopes[k] <- slope
  valid <- TRUE
  if (n > k) for (t in seq.int(k + 1L, n)) {
    old_level <- level
    old_slope <- slope
    phase <- ((t - 1L) %% period) + 1L
    if (method == "ses") {
      fitted[t] <- old_level
      level <- alpha * y[t] + (1 - alpha) * old_level
    } else if (method == "holt") {
      fitted[t] <- old_level + old_slope
      level <- alpha * y[t] + (1 - alpha) * fitted[t]
      slope <- beta * (level - old_level) + (1 - beta) * old_slope
    } else {
      old_season <- seasonal[phase]
      base <- old_level + old_slope
      if (type == "multiplicative" && (old_season <= 0 || base <= 0)) { valid <- FALSE; break }
      fitted[t] <- if (type == "additive") base + old_season else base * old_season
      adjusted <- if (type == "additive") y[t] - old_season else y[t] / old_season
      level <- alpha * adjusted + (1 - alpha) * base
      slope <- beta * (level - old_level) + (1 - beta) * old_slope
      if (!is.finite(level) || (type == "multiplicative" && level <= 0)) { valid <- FALSE; break }
      # Use the current-level seasonal update documented by stats::HoltWinters.
      observed_season <- if (type == "additive") y[t] - level else y[t] / level
      seasonal[phase] <- gamma * observed_season + (1 - gamma) * old_season
    }
    levels[t] <- level
    slopes[t] <- slope
    if (!all(is.finite(c(level, slope)))) { valid <- FALSE; break }
  }
  next_phase <- (n %% period) + 1L
  next_forecast <- if (method == "ses") level else if (method == "holt") level + slope else if (type == "additive") {
    level + slope + seasonal[next_phase]
  } else (level + slope) * seasonal[next_phase]
  if (method == "winters" && type == "multiplicative" &&
      (level + slope <= 0 || any(seasonal <= 0))) valid <- FALSE
  list(fitted = fitted, forecast = if (valid) next_forecast else NA_real_,
       level = levels, slope = slopes, seasonal = seasonal, valid = valid)
}

pp_smoothing <- function(y, method = "ses", parameter_mode = "manual",
                         alpha = 0.2, beta = 0.1, gamma = 0.1,
                         init_mode = "regression", init_count = NULL,
                         init_level = NA_real_, init_slope = NA_real_,
                         period = 1L, type = "additive", start_phase = 1L) {
  y <- pp_series(y)
  if (!method %in% c("ses", "holt", "winters")) pp_stop("Unknown smoothing method.")
  if (!parameter_mode %in% c("manual", "auto")) pp_stop("Choose manual or automatic parameter selection.")
  if (method == "winters") {
    period <- pp_integer(period, "Season length", 2L)
    start_phase <- pp_integer(start_phase, "Starting season", 1L, period)
    if (type == "multiplicative" && any(y <= 0)) pp_stop("Multiplicative Winters requires strictly positive observations. Choose Additive for this series.")
  } else period <- 1L
  if (is.null(init_count) || !length(init_count) || is.na(init_count)) {
    init_count <- if (method == "winters") 2L * period else if (init_mode == "manual") 0L else 3L
  }
  initial <- pp_initialization(y, method, init_mode, init_count, init_level, init_slope,
                               period, type, start_phase)
  number <- switch(method, ses = 1L, holt = 2L, winters = 3L)
  parameters <- c(alpha = alpha, beta = beta, gamma = gamma)[seq_len(number)]
  optimization <- NULL
  if (parameter_mode == "auto") {
    if (length(y) <= initial$count) pp_stop("Automatic parameter selection needs observations after initialization.")
    objective <- function(p) {
      values <- c(p, rep(0, 3L - length(p)))
      path <- pp_smoothing_path(y, method, initial, values[1], values[2], values[3], period, type)
      if (!path$valid || !is.finite(path$forecast)) return(1e100)
      errors <- y - path$fitted
      value <- sum(errors[is.finite(errors)]^2)
      if (is.finite(value)) value else 1e100
    }
    if (number == 1L) {
      candidates <- c(0, stats::optimize(objective, c(0, 1), tol = 1e-8)$minimum, 1)
      scores <- vapply(candidates, objective, numeric(1))
      parameters <- c(alpha = candidates[which.min(scores)])
      optimization <- min(scores)
    } else {
      # The error surface can have several low points, so the search also starts from the best points of a grid.
      grid <- as.matrix(expand.grid(rep(list(c(0, 0.1, 0.3, 0.6, 1)), number)))
      grid <- grid[order(apply(grid, 1L, objective))[1:6], , drop = FALSE]
      starts <- c(lapply(c(0.1, 0.5, 0.9), rep, number), lapply(seq_len(nrow(grid)), function(i) unname(grid[i, ])))
      fits <- lapply(starts, function(start) {
        tryCatch(stats::optim(start, objective, method = "L-BFGS-B",
                              lower = rep(0, number), upper = rep(1, number)), error = function(e) NULL)
      })
      fits <- Filter(function(fit) !is.null(fit) && fit$convergence == 0 &&
                       is.finite(fit$value) && fit$value < 1e99, fits)
      if (!length(fits)) pp_stop("Parameter optimization did not converge. Try manual parameters or different initialization values.")
      best <- fits[[which.min(vapply(fits, function(fit) fit$value, numeric(1)))]]
      parameters <- stats::setNames(best$par, c("alpha", "beta", "gamma")[seq_len(number)])
      optimization <- best$value
    }
  } else for (name in names(parameters)) parameters[[name]] <- pp_number(parameters[[name]], name, 0, 1)
  values <- c(unname(parameters), rep(0, 3L - number))
  path <- pp_smoothing_path(y, method, initial, values[1], values[2], values[3], period, type)
  if (!path$valid) pp_stop("These parameters lead to an invalid smoothing state. Try an additive model or different parameters and initialization.")
  label <- switch(method, ses = "Simple Exponential Smoothing", holt = "Holt's Method", winters = "Winters' Method")
  params <- c(as.list(parameters), list(Parameter_selection = parameter_mode,
              Initialization = init_mode, Initialization_observations = initial$count,
              Initial_level = initial$level))
  if (method != "ses") params$Initial_slope <- initial$slope
  if (method == "winters") params <- c(params, list(Season_length = period, Seasonality = type))
  notes <- if (!is.null(initial$regression)) initial$regression$note else character()
  if (parameter_mode == "auto") notes <- c(notes, "Optimization minimizes historical squared errors with fixed initialization; it is not an independent forecast test or a guarantee of a global optimum.")
  last <- length(y)
  ahead <- switch(method, ses = list(type = "flat"),
    holt = list(type = "trend", level = path$level[last], slope = path$slope[last]),
    winters = list(type = "seasonal", level = path$level[last], slope = path$slope[last],
                   factors = path$seasonal, last = last, combine = type))
  pp_result(label, y, path$fitted, path$forecast, params,
            accuracy_label = if (parameter_mode == "auto") "Parameter-fitting accuracy (not independent test accuracy)" else "Historical one-step accuracy after initialization",
            details = list(initialization = initial, states = path, optimization_sse = optimization), warnings = notes,
            ahead = ahead)
}

pp_seasonal_factors <- function(y, period = 4L, start_phase = 1L) {
  y <- pp_series(y)
  period <- pp_integer(period, "Season length", 2L)
  start_phase <- pp_integer(start_phase, "Starting season", 1L, period)
  if (length(y) < 2L * period) pp_stop(sprintf("Quick and Dirty seasonal factors require at least %d observations (two cycles).", 2L * period))
  if (any(y <= 0)) pp_stop("Ratio seasonal factors require strictly positive observations. Use additive seasonal decomposition for data containing zeros or negative values.")
  phase <- pp_phases(length(y), period, start_phase)
  raw <- as.numeric(tapply(y / mean(y), factor(phase, levels = seq_len(period)), mean))
  factors <- raw / mean(raw)
  adjusted <- y / factors[phase]
  baseline <- mean(adjusted)
  fitted <- baseline * factors[phase]
  next_phase <- ((length(y) + start_phase - 1L) %% period) + 1L
  pp_result("Seasonal Factors - Quick and Dirty", y, fitted, baseline * factors[next_phase],
            list(Season_length = period, Starting_season = start_phase, Deseasonalized_level = baseline),
            accuracy_label = "In-sample seasonal fit (not independent test accuracy)",
            details = list(seasonal = data.frame(Season = seq_len(period), Factor = factors),
                           decomposition = data.frame(Position = seq_along(y), Actual = y,
                                                       Adjusted = adjusted, Seasonal = factors[phase])),
            warnings = "Quick and Dirty estimates a repeating seasonal pattern around a level; it does not model a trend. Factors are normalized to have mean 1.",
            ahead = list(type = "seasonal", level = baseline, slope = 0, factors = factors,
                         last = length(y) + start_phase - 1L, combine = "multiplicative"))
}

pp_seasonal_decomposition <- function(y, period = 4L, type = "multiplicative", start_phase = 1L) {
  y <- pp_series(y)
  decomposition <- pp_decomposition(y, period, type, start_phase, fill_ends = TRUE)
  regression <- pp_regression(decomposition$adjusted)
  next_base <- regression$level + regression$slope
  next_factor <- decomposition$factors[(length(y) %% period) + 1L]
  fitted <- if (type == "additive") regression$fitted + decomposition$component else regression$fitted * decomposition$component
  if (type == "multiplicative" && (any(regression$fitted <= 0) || next_base <= 0)) {
    pp_stop("The fitted trend becomes non-positive. Use additive decomposition or a different method.")
  }
  next_forecast <- if (type == "additive") next_base + next_factor else next_base * next_factor
  pp_result("Seasonal Decomposition with Moving Averages", y, fitted, next_forecast,
            list(Season_length = period, Seasonality = type,
                 Trend_intercept = regression$intercept, Trend_slope = regression$slope),
            accuracy_label = "In-sample decomposition/trend fit (not independent test accuracy)",
            details = list(seasonal = data.frame(Season = pp_phases(period, period, start_phase),
                                                Factor = decomposition$factors),
                           regression = regression,
                           decomposition = data.frame(Position = seq_along(y), Actual = y,
                             Trend = decomposition$trend, Seasonal = decomposition$component,
                             Adjusted = decomposition$adjusted, Remainder = decomposition$remainder)),
            warnings = c(regression$note, "The moving average does not reach the first and last periods. They take the nearest average (odd season length) or the mean of the two nearest (even). Seasonal factors use the fitted sample; the displayed historical fit is not a real-time forecast test."),
            ahead = list(type = "seasonal", level = regression$level, slope = regression$slope,
                         factors = decomposition$factors, last = length(y), combine = type))
}

# Limits of the automatic search that are shown on the page: p, q and the sum of all AR and MA orders (p + q + P + Q).
# The differences d and D do not count. In the forecast package the stepwise search does not apply max.order, so the
# orders of the returned model are checked here.
pp_arima_max_order <- 5L
pp_arima_orders <- function(model) {
  order <- forecast::arimaorder(model)
  vapply(c(p = "p", d = "d", q = "q", P = "P", D = "D", Q = "Q"), function(name)
    if (name %in% names(order)) as.integer(order[[name]]) else 0L, integer(1))
}
pp_arima_within <- function(model, max_p, max_q, seasonal) {
  order <- pp_arima_orders(model)
  most <- if (seasonal) c(P = 2L, D = 1L, Q = 2L) else c(P = 0L, D = 0L, Q = 0L)
  all(order <= c(p = max_p, d = 2L, q = max_q, most)) && sum(order[c("p", "q", "P", "Q")]) <= pp_arima_max_order
}

pp_box_jenkins <- function(y, family = "arima", p = 1L, d = 1L, q = 1L,
                           include_constant = TRUE, period = 1L, start_phase = 1L,
                           seasonal_search = FALSE, max_p = 5L, max_q = 5L,
                           search_mode = "thorough") {
  y <- pp_series(y)
  if (!requireNamespace("forecast", quietly = TRUE)) pp_stop("The forecast package is required for Box-Jenkins models.")
  if (length(y) < 4L) pp_stop("Box-Jenkins estimation requires at least four observations, and more for higher-order models.")
  if (stats::sd(y) < 1e-12) pp_stop("The series is constant. ACF/PACF and Box-Jenkins estimation are not informative; use a level forecasting method.")
  period <- pp_integer(period, "Season length", 1L)
  if (period > 1L) start_phase <- pp_integer(start_phase, "Starting season", 1L, period) else start_phase <- 1L
  x <- stats::ts(y, start = c(1L, start_phase), frequency = period)
  captured <- character()
  rejected <- NULL
  model <- withCallingHandlers({
    if (family == "auto_arima") {
      max_p <- pp_integer(max_p, "Maximum p", 0L, 10L)
      max_q <- pp_integer(max_q, "Maximum q", 0L, 10L)
      if (!search_mode %in% c("thorough", "fast")) pp_stop("Choose thorough or fast ARIMA search.")
      if (isTRUE(seasonal_search) && period == 1L) {
        pp_stop("Seasonal ARIMA search needs a season length above 1, for example 12 for monthly data. Enter the season length or untick the seasonal option.")
      }
      seasonal_search <- isTRUE(seasonal_search)
      if (seasonal_search && length(y) < 2L * period + 1L) pp_stop("Seasonal ARIMA search needs more than two complete cycles.")
      search <- function(stepwise) forecast::auto.arima(x, max.p = max_p, max.q = max_q,
                           start.p = min(2L, max_p), start.q = min(2L, max_q),
                           max.P = if (seasonal_search) 2L else 0L,
                           max.Q = if (seasonal_search) 2L else 0L,
                           max.order = pp_arima_max_order, max.d = 2L, max.D = if (seasonal_search) 1L else 0L,
                           seasonal = seasonal_search, ic = "aicc",
                           allowmean = isTRUE(include_constant), allowdrift = isTRUE(include_constant),
                           stepwise = stepwise, approximation = FALSE)
      limits <- sprintf("(p up to %d, q up to %d, at most %d AR and MA terms in total)", max_p, max_q, pp_arima_max_order)
      found <- search(search_mode == "fast")
      # The orders of a model outside the limits are not cut: its coefficients belong to those orders. The thorough
      # search applies the limits to every candidate, so it looks for another model.
      if (search_mode == "fast" && !pp_arima_within(found, max_p, max_q, seasonal_search)) {
        rejected <- pp_arima_name(forecast::arimaorder(found))
        captured <- character()
        found <- tryCatch(search(FALSE), error = function(e) NULL)
      }
      if (is.null(found) || !pp_arima_within(found, max_p, max_q, seasonal_search)) pp_stop(sprintf(
        "The search found no ARIMA model within the limits %s. Change the largest p or q, or enter the orders yourself with the ARIMA method.", limits))
      found
    } else {
      if (family != "arima") pp_stop("Unknown Box-Jenkins family.")
      p <- pp_integer(p, "p", 0L, 20L)
      d <- pp_integer(d, "d", 0L, 2L)
      q <- pp_integer(q, "q", 0L, 20L)
      estimated <- p + q + as.integer(isTRUE(include_constant) && d <= 1L) + 1L
      if (length(y) - d <= estimated + 1L) pp_stop("There are too few observations for these orders. Reduce p/q/d or provide more data.")
      forecast::Arima(x, order = c(p, d, q), seasonal = c(0L, 0L, 0L),
                      include.mean = isTRUE(include_constant) && d == 0L,
                      include.drift = isTRUE(include_constant) && d == 1L, method = "ML")
    }
  }, warning = function(w) { captured <<- c(captured, conditionMessage(w)); invokeRestart("muffleWarning") })
  if (!is.null(model$code) && model$code != 0L) pp_stop("ARIMA estimation did not converge. Reduce the model orders or try different ones.")
  if (any(!is.finite(stats::coef(model))) || !is.finite(model$sigma2)) pp_stop("ARIMA estimation did not return finite parameters.")
  predictions <- forecast::forecast(model, h = 1L, level = c(80, 95))
  fitted <- as.numeric(stats::fitted(model))
  order <- forecast::arimaorder(model)
  differences <- unname(order["d"])
  seasonal_d <- if ("D" %in% names(order)) unname(order["D"]) else 0L
  transformed <- y
  if (seasonal_d > 0L) transformed <- diff(transformed, lag = period, differences = seasonal_d)
  if (differences > 0L) transformed <- diff(transformed, differences = differences)
  exclude <- differences + seasonal_d * period
  if (exclude > 0L) fitted[seq_len(min(exclude, length(y)))] <- NA_real_
  coefficients <- stats::coef(model)
  standard_errors <- if (length(coefficients)) {
    variance <- diag(model$var.coef)
    ifelse(is.finite(variance) & variance >= 0, sqrt(pmax(0, variance)), NA_real_)
  } else numeric()
  residuals <- as.numeric(stats::residuals(model))
  residuals <- residuals[is.finite(residuals)]
  fit_df <- sum(order[intersect(c("p", "q", "P", "Q"), names(order))])
  lag <- min(if (period > 1L) 2L * period else 10L, floor(length(residuals) / 5L))
  ljung <- if (lag > fit_df && stats::sd(residuals) > 1e-12) {
    stats::Box.test(residuals, lag = lag, fitdf = fit_df, type = "Ljung-Box")$p.value
  } else NA_real_
  parameters <- c(as.list(order), list(Constant_allowed = isTRUE(include_constant),
                                      Constant_in_model = any(c("intercept", "drift") %in% names(coefficients)),
                                      AIC = model$aic, AICc = model$aicc, BIC = model$bic,
                                      Residual_variance = model$sigma2))
  if (family == "auto_arima") parameters <- c(parameters, list(Selection = "AICc",
     Search = if (length(rejected)) "Thorough, after Stepwise left the limits" else if (search_mode == "fast") "Stepwise" else "Thorough",
     Maximum_p = max_p, Maximum_q = max_q, Maximum_total_order = pp_arima_max_order,
     Seasonal_search = seasonal_search))
  label <- if (family == "auto_arima") "Auto ARIMA" else "ARIMA"
  notes <- c(captured, "Historical fitted accuracy uses parameters estimated on the sample. Prediction intervals are model-based and do not guarantee coverage.")
  ma_terms <- stats::coef(model)[grepl("^ma[0-9]+$", names(stats::coef(model)))]
  if (length(ma_terms) && min(Mod(polyroot(c(1, ma_terms)))) < 1.01) notes <- c(notes,
    "The moving average part is at the edge of its allowed range (not invertible), so other coefficients can fit almost equally well and the forecast is uncertain. Try a smaller q or d.")
  if (family == "arima" && isTRUE(include_constant) && order[["d"]] == 2L) notes <- c(notes, "A constant is not used when d = 2.")
  if (length(rejected)) notes <- c(notes, sprintf(
    "The Stepwise search chose %s, which is outside the limits %s. The Thorough search was used instead.", rejected, limits))
  if (family == "auto_arima") notes <- c(notes, "Automatic selection minimizes AICc within the displayed search limits; it does not guarantee the lowest future forecast error.")
  if (is.finite(ljung) && ljung < 0.05) notes <- c(notes, "Residual autocorrelation remains significant in the Ljung-Box check; review the model specification.")
  pp_result(label, y, fitted, as.numeric(predictions$mean[1]), parameters,
            accuracy_label = "In-sample model fit (not independent test accuracy)",
            details = list(model = model, model_name = pp_arima_name(order), thorough_instead = length(rejected) > 0L, transformed = transformed,
                estimates = data.frame(Parameter = names(coefficients), Estimate = unname(coefficients),
                                        Standard_error = unname(standard_errors)),
                intervals = data.frame(Level = c("80%", "95%"),
                  Lower = as.numeric(predictions$lower[1, ]), Upper = as.numeric(predictions$upper[1, ])),
                residuals = residuals, ljung_box_p = ljung, ljung_box_lag = lag,
                course = pp_course_notation(model)), warnings = notes,
            ahead = list(type = "model", model = model))
}

# AR, MA and ARMA are ARIMA models with some orders equal to 0, so the name states the special case.
pp_arima_name <- function(order) {
  value <- function(name) if (name %in% names(order)) as.integer(order[[name]]) else 0L
  p <- value("p"); d <- value("d"); q <- value("q")
  name <- sprintf("ARIMA(%d,%d,%d)", p, d, q)
  if (value("P") + value("D") + value("Q") > 0L) {
    return(sprintf("%s(%d,%d,%d)[%d]", name, value("P"), value("D"), value("Q"), value("Frequency")))
  }
  if (d > 0L || p + q == 0L) return(name)
  paste0(name, ", the same as ", if (q == 0L) sprintf("AR(%d)", p) else if (p == 0L) sprintf("MA(%d)", q) else sprintf("ARMA(%d,%d)", p, q))
}

# With p = d = q = 0 the forecast depends on the other parts of the fitted model, not on what the user allowed:
# a seasonal part, a mean, or neither of them. NULL for every other model.
pp_arima_level_note <- function(result) {
  model <- result$details$model
  order <- pp_arima_orders(model)
  if (sum(order[c("p", "d", "q")]) > 0L) return(NULL)
  if (sum(order[c("P", "D", "Q")]) > 0L) return(sprintf(
    "p, d and q are 0, so the forecast comes from the seasonal part of the model: P = %d, D = %d, Q = %d with season length %d.",
    order[["P"]], order[["D"]], order[["Q"]], model$arma[5L]))
  coefficients <- stats::coef(model)
  if ("intercept" %in% names(coefficients)) return(sprintf(
    "With p = d = q = 0 the model uses no earlier value, difference or shock, so every forecast is the average of the series, %s.",
    format(signif(coefficients[["intercept"]], 6), scientific = FALSE, trim = TRUE)))
  paste("With p = d = q = 0 and no mean in the model every forecast is 0.",
    if (!isTRUE(result$parameters$Constant_allowed)) "Tick \"Allow a mean / drift where appropriate\" to forecast the average of the series instead."
    else "A mean was allowed, but the search found a better AICc without it.")
}

# The fitted model in the course (Nahmias) notation. With W(t) the series after differencing,
# W(t) = c + a1 W(t-1) + ... + ap W(t-p) + e(t) - b1 e(t-1) - ... - bq e(t-q).
# R writes phi(B) Phi(B^s) (W(t) - m) = theta(B) Theta(B^s) e(t), with phi(B) = 1 - sum(ar_i B^i),
# theta(B) = 1 + sum(ma_j B^j) and the seasonal factors in B^s, where m is the mean of W(t): the
# intercept (no differencing), the drift (one regular difference) or s x drift (one seasonal
# difference). Multiplying the factors out gives 1 - sum(a_k B^k) and 1 - sum(b_k B^k), so
# c = m (1 - sum(a_k)). A non-seasonal model keeps a_i = ar_i and b_j = -ma_j.
pp_course_notation <- function(model) {
  coefficients <- stats::coef(model)
  pick <- function(prefix) coefficients[grepl(sprintf("^%s[0-9]+$", prefix), names(coefficients))]
  ar <- pick("ar"); ma <- pick("ma"); sar <- pick("sar"); sma <- pick("sma")
  period <- model$arma[5L]; d <- model$arma[6L]; seasonal_d <- model$arma[7L]
  # Expands a regular factor (lags 1..p) times a seasonal factor (lags s, 2s, ...). Each lag keeps
  # its course coefficient (a_k, or b_k for moving-average terms) and the R estimates it comes from.
  expand <- function(regular, seasonal, prefix) {
    regular_part <- c(list(list(lag = 0L, value = 1, name = "")),
      lapply(seq_along(regular), function(i) list(lag = i, value = unname(regular[[i]]), name = names(regular)[i])))
    seasonal_part <- c(list(list(lag = 0L, value = 1, name = "")),
      lapply(seq_along(seasonal), function(j) list(lag = j * period, value = unname(seasonal[[j]]), name = names(seasonal)[j])))
    terms <- list()
    for (x in regular_part) for (y in seasonal_part) {
      if (x$lag + y$lag == 0L) next
      # AR factors are 1 - ar B^i: a product of two lag terms enters 1 - sum(a_k B^k) with a minus sign.
      # MA factors are 1 + ma B^j: every term enters 1 - sum(b_k B^k) with a minus sign.
      both <- nzchar(x$name) && nzchar(y$name)
      # Adding 0 turns a negative zero into 0.
      value <- (if (prefix == "a") (if (both) -1 else 1) * x$value * y$value else -x$value * y$value) + 0
      sign <- if (prefix == "a") (if (both) "-" else "") else "-"
      source <- paste0(sign, paste(c(x$name, y$name)[nzchar(c(x$name, y$name))], collapse = " x "))
      key <- as.character(x$lag + y$lag)
      previous <- terms[[key]]
      terms[[key]] <- if (is.null(previous)) list(lag = x$lag + y$lag, value = value, source = source) else
        list(lag = previous$lag, value = previous$value + value,
             source = paste(previous$source, if (startsWith(source, "-")) sub("^-", "- ", source) else paste("+", source)))
    }
    terms <- terms[order(vapply(terms, `[[`, integer(1), "lag"))]
    data.frame(Term = sprintf("%s%d", rep(prefix, length(terms)), vapply(terms, `[[`, integer(1), "lag")),
               Value = vapply(terms, `[[`, numeric(1), "value"),
               From_R_estimate = vapply(terms, `[[`, character(1), "source"),
               lag = vapply(terms, `[[`, integer(1), "lag"), stringsAsFactors = FALSE)
  }
  a <- expand(ar, sar, "a")
  b <- expand(ma, sma, "b")
  notes <- character()
  mean_value <- NULL
  if ("intercept" %in% names(coefficients) && d + seasonal_d == 0L) {
    mean_value <- unname(coefficients[["intercept"]]); mean_source <- "intercept"
  }
  if ("drift" %in% names(coefficients)) {
    if (d + seasonal_d == 1L) {
      steps <- if (seasonal_d == 1L) period else 1L
      mean_value <- steps * unname(coefficients[["drift"]])
      mean_source <- if (steps > 1L) sprintf("%d x drift", steps) else "drift"
      if (steps > 1L) notes <- c(notes, sprintf("The mean of W(t) is %d x drift because a seasonal difference spans %d periods.", steps, steps))
    } else notes <- c(notes, "The drift is a time trend in this model; the course equation below leaves it out.")
  }
  constant <- if (!is.null(mean_value)) mean_value * (1 - sum(a$Value)) else NULL
  # Rounding noise of an estimate that is 0, compared with the size of the errors of the model.
  if (!is.null(constant) && abs(constant) <= 1e-9 * sqrt(model$sigma2)) constant <- 0
  series <- if (seasonal_d > 0L) "W(t)" else switch(as.character(d), "0" = "D(t)", "1" = "U(t)", "2" = "V(t)", "W(t)")
  lagged <- function(k) sub("(t)", sprintf("(t-%d)", k), series, fixed = TRUE)
  number <- function(x) format(signif(abs(x), 6), scientific = FALSE, trim = TRUE)
  sign <- function(x) if (x < 0) "-" else "+"
  # number() gives the size only. The sign of the constant stands in front of it without a space, as in -2 + e(t).
  terms <- c(if (!is.null(constant)) paste0(if (constant < 0) "-" else "", number(constant)) else NULL,
    vapply(seq_len(nrow(a)), function(i) sprintf("%s %s %s", sign(a$Value[i]), number(a$Value[i]), lagged(a$lag[i])), character(1)),
    "+ e(t)",
    # The e(t-k) term is -b_k e(t-k), so its printed sign is the opposite of b_k.
    vapply(seq_len(nrow(b)), function(j) sprintf("%s %s e(t-%d)", sign(-b$Value[j]), number(b$Value[j]), b$lag[j]), character(1)))
  equation <- sub("^\\+ ", "", paste(terms, collapse = " "))
  regular_names <- c("D(t)", "U(t)", "V(t)")
  regular_definition <- c("", "U(t) = D(t) - D(t-1)", "V(t) = U(t) - U(t-1) and U(t) = D(t) - D(t-1)")
  definition <- if (seasonal_d == 0L) {
    if (d == 0L) "" else if (d <= 2L) paste0(", where ", regular_definition[d + 1L]) else sprintf(", where W(t) is D(t) after %d differences", d)
  } else if (seasonal_d == 1L && d <= 2L) {
    base <- regular_names[d + 1L]
    paste0(", where W(t) = ", sub("(t)", "(t)", base, fixed = TRUE), " - ", sub("(t)", sprintf("(t-%d)", period), base, fixed = TRUE),
           if (d > 0L) paste0(" and ", regular_definition[d + 1L]) else "")
  } else sprintf(", where W(t) is D(t) after %d regular and %d seasonal (lag %d) differences", d, seasonal_d, period)
  if (nrow(a) + nrow(b) > length(ar) + length(ma)) {
    notes <- c(notes, sprintf("The seasonal factors (lag %d) are multiplied out, so a and b include the seasonal lags and their products with the regular lags.", period))
  }
  table <- rbind(
    if (!is.null(constant)) data.frame(Term = "c", Value = constant,
      From_R_estimate = sprintf("%s x (1 - sum of a)", mean_source), stringsAsFactors = FALSE),
    a[c("Term", "Value", "From_R_estimate")], b[c("Term", "Value", "From_R_estimate")])
  rownames(table) <- NULL
  list(equation = paste0(series, " = ", equation, definition), table = table, note = paste(notes, collapse = " "))
}

pp_catalog <- function() {
  data.frame(id = c("moving_average", "weighted_average", "ses", "seasonal_factors", "holt",
                    "decomposition", "winters", "arima", "auto_arima"),
             label = c("Moving Average", "Weighted Moving Average", "Simple Exponential Smoothing",
                        "Seasonal Factors - Quick and Dirty", "Holt's Method",
                        "Seasonal Decomposition with Moving Averages", "Winters' Method", "ARIMA", "Auto ARIMA"),
             group = c(rep("Stationary Series", 4), "Trend Series", rep("Seasonal Series", 2),
                       rep("Box-Jenkins", 2)), stringsAsFactors = FALSE)
}

# Methods for stationary series lag behind a trend. The note appears when the slope of a fitted line is
# significant at the 5% level and the line changes by more than 20% of the series mean over the sample.
pp_trend_note <- function(y) {
  n <- length(y)
  if (n < 4L || !all(is.finite(y)) || stats::sd(y) < 1e-12) return(character())
  position <- seq_len(n)
  coefficients <- summary(stats::lm(y ~ position))$coefficients
  if (nrow(coefficients) < 2L) return(character())
  slope <- coefficients[2L, 1L]
  p_value <- coefficients[2L, 4L]
  change <- abs(slope) * (n - 1L)
  if (!is.finite(p_value) || p_value >= 0.05 || change <= 0.2 * abs(mean(y))) return(character())
  sprintf(paste("The data have a %s trend: a fitted line %s by %s per period (%s over the sample, p %s).",
                "Methods for stationary series lag behind a trend; compare Holt's or Winters' method."),
          if (slope > 0) "rising" else "falling", if (slope > 0) "rises" else "falls",
          format(abs(slope), digits = 4), format(change, digits = 4),
          if (p_value < 0.001) "< 0.001" else paste("=", format(p_value, digits = 2)))
}

pp_fit <- function(method, y, params = list()) {
  value <- function(name, default = NULL) if (is.null(params[[name]])) default else params[[name]]
  result <- pp_fit_method(method, y, value)
  if (method %in% c("moving_average", "weighted_average", "ses", "seasonal_factors")) {
    result$warnings <- unique(c(result$warnings, pp_trend_note(result$actual)))
  }
  result
}

pp_fit_method <- function(method, y, value) {
  switch(method,
    moving_average = pp_moving_average(y, value("n", 3L), value("parameter_mode", "manual"), value("search_max")),
    weighted_average = pp_weighted_average(y, value("n", 3L), value("weights", c(0.5, 0.3, 0.2)), value("parameter_mode", "manual")),
    ses = , holt = , winters = pp_smoothing(y, method, value("parameter_mode", "manual"),
      value("alpha", 0.2), value("beta", 0.1), value("gamma", 0.1), value("init_mode", "regression"),
      value("init_count"), value("init_level", NA_real_), value("init_slope", NA_real_),
      value("period", 1L), value("type", "multiplicative"), value("start_phase", 1L)),
    seasonal_factors = pp_seasonal_factors(y, value("period", 4L), value("start_phase", 1L)),
    decomposition = pp_seasonal_decomposition(y, value("period", 4L), value("type", "multiplicative"), value("start_phase", 1L)),
    arima = , auto_arima = pp_box_jenkins(y, method,
      value("p", 1L), value("d", 1L), value("q", 1L), value("include_constant", TRUE),
      value("period", 1L), value("start_phase", 1L), value("seasonal_search", FALSE),
      value("max_p", 5L), value("max_q", 5L), value("search_mode", "thorough")),
    pp_stop("Unknown forecasting method."))
}
