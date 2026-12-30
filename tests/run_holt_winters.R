# Holt's and Winters' methods against references that do not use the app's code: worked course
# solutions (Nahmias notation), hand-written arithmetic, a classical decomposition and a least-squares
# line written out here, R's stats::HoltWinters (a separate C implementation) and a grid search.
local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  app <- if (is.na(script)) getwd() else dirname(dirname(normalizePath(script)))
  for (file in list.files(file.path(app, "R"), pattern = "[.]R$", full.names = TRUE))
    sys.source(file, envir = environment())

  passed <- 0L; failed <- 0L
  check <- function(name, code) {
    ok <- tryCatch({ force(code); TRUE }, error = function(e) { cat("FAIL", name, "-", conditionMessage(e), "\n"); FALSE })
    if (ok) { passed <<- passed + 1L; cat("PASS", name, "\n") } else failed <<- failed + 1L
  }
  near <- function(x, y, tol = 1e-9) {
    x <- as.numeric(x); y <- as.numeric(y)
    if (length(x) != length(y) || any(!is.finite(x)) || any(abs(x - y) > tol * pmax(1, abs(y))))
      stop(sprintf("expected %s, got %s", paste(signif(y, 10), collapse = ", "), paste(signif(x, 10), collapse = ", ")))
  }
  fails_with <- function(expr, pattern) {
    message <- tryCatch({ force(expr); "" }, error = conditionMessage)
    if (!grepl(pattern, message, ignore.case = TRUE)) stop("expected an error matching '", pattern, "', got '", message, "'")
  }

  # Classical decomposition of the initialization prefix: centred moving average, ratio (or difference)
  # to it, mean for each position in the cycle counted from the first row, normalized to mean 1 (or 0).
  hand_figure <- function(x, f, type) {
    n <- length(x)
    weights <- if (f %% 2L == 0L) c(0.5, rep(1, f - 1L), 0.5) / f else rep(1, f) / f
    half <- (length(weights) - 1L) %/% 2L
    trend <- rep(NA_real_, n)
    for (t in seq.int(half + 1L, n - half)) trend[t] <- sum(weights * x[(t - half):(t + half)])
    ratio <- if (type == "additive") x - trend else x / trend
    raw <- vapply(seq_len(f), function(j) mean(ratio[seq.int(j, n, by = f)], na.rm = TRUE), numeric(1))
    if (type == "additive") raw - mean(raw) else raw / mean(raw)
  }
  # Least-squares line D = a + b t over t = 1..k (closed form); the level is the line at t = k.
  least_squares <- function(x) {
    t <- seq_along(x)
    slope <- sum((t - mean(t)) * (x - mean(x))) / sum((t - mean(t))^2)
    intercept <- mean(x) - slope * mean(t)
    list(intercept = intercept, slope = slope, level = intercept + slope * length(x))
  }
  # Textbook recursion S, G, c with one-step forecasts; used where HoltWinters cannot go (alpha = 0)
  # and for the grid search. Multiplicative states must stay positive, as in the app.
  textbook <- function(y, k, level, slope, alpha, beta, gamma = 0, figure = numeric(), f = 1L, type = "additive") {
    n <- length(y); fitted <- rep(NA_real_, n); s <- figure
    if (n > k) for (t in seq.int(k + 1L, n)) {
      j <- ((t - 1L) %% f) + 1L
      if (!length(s)) {
        fitted[t] <- level + slope
        new_level <- alpha * y[t] + (1 - alpha) * fitted[t]
      } else if (type == "additive") {
        fitted[t] <- level + slope + s[j]
        new_level <- alpha * (y[t] - s[j]) + (1 - alpha) * (level + slope)
        s[j] <- gamma * (y[t] - new_level) + (1 - gamma) * s[j]
      } else {
        if (level + slope <= 0 || s[j] <= 0) return(list(sse = Inf))
        fitted[t] <- (level + slope) * s[j]
        new_level <- alpha * (y[t] / s[j]) + (1 - alpha) * (level + slope)
        if (new_level <= 0) return(list(sse = Inf))
        s[j] <- gamma * (y[t] / new_level) + (1 - gamma) * s[j]
      }
      slope <- beta * (new_level - level) + (1 - beta) * slope
      level <- new_level
    }
    j <- (n %% f) + 1L
    list(fitted = fitted, sse = sum((y - fitted)^2, na.rm = TRUE), level = level, slope = slope, seasonal = s,
         forecast = if (!length(s)) level + slope else if (type == "additive") level + slope + s[j] else (level + slope) * s[j])
  }
  # stats::HoltWinters keeps its starting state after observation 2 (trend model) or after one cycle
  # (seasonal model). The series is cut so that its first forecast is the app's first forecast, period
  # k + 1; the starting seasonal factors are listed from that period on, in the cycle of the first row.
  hw_reference <- function(y, k, level, slope, alpha, beta, gamma = FALSE, figure = NULL, f = 1L, type = "additive") {
    n <- length(y)
    if (isFALSE(gamma)) return(stats::HoltWinters(c(0, 0, y[(k + 1L):n]), alpha = alpha, beta = beta, gamma = FALSE,
                                                  l.start = level, b.start = slope))
    stats::HoltWinters(stats::ts(y[(k - f + 1L):n], frequency = f), alpha = alpha, beta = beta, gamma = gamma,
                       seasonal = type, l.start = level, b.start = slope,
                       s.start = figure[((k + seq_len(f) - 1L) %% f) + 1L])
  }

  check("Course problem 6: regression gives a = 32.8, b = 7.40 and the week-6 forecast 77.20", {
    result <- pp_smoothing(c(40, 48, 55, 62, 70), "holt", init_mode = "regression", init_count = 5)
    initial <- result$details$initialization
    near(c(initial$regression$intercept, initial$slope, initial$level), c(32.8, 7.4, 69.8))
    near(result$forecast, 77.2)                     # a + 6b
    near(initial$level + 2 * initial$slope, 84.6)   # a + 7b, week 7 in the solution
    stopifnot(result$metrics$count == 0L, all(is.na(result$fitted)))
    fails_with(pp_smoothing(c(40, 48, 55, 62, 70), "holt", parameter_mode = "auto", init_count = 5),
               "observations after initialization")
  })

  check("Course problem 7: Holt gives S1 = 218, G1 = 15.30 and F(1,2) = 233.30", {
    # Row 1 stands for t = 0, where manual initialization places S0 = 200 and G0 = 15.
    result <- pp_smoothing(c(200, 230), "holt", alpha = 0.2, beta = 0.1, init_mode = "manual",
                           init_count = 1, init_level = 200, init_slope = 15)
    states <- result$details$states
    near(result$fitted[2], 215)
    near(c(states$level[2], states$slope[2]), c(218, 15.3))
    near(result$forecast, 233.3)
    near(states$level[2] + 2 * states$slope[2], 248.6)   # F(1,3) in the solution, from the same states
    near(c(result$metrics$mad, result$metrics$mse, result$metrics$mape), c(15, 225, 100 * 15 / 230))
  })

  check("Course problem 9: Winters gives S1 = 106, G1 = 5.10, c1 = 0.8030 and F(1,2) = 133.32", {
    cycle <- c(0.80, 1.20, 1.40, 0.60)
    # Two flat cycles of 100 x c decompose into exactly the course factors; S0 and G0 are entered manually.
    result <- pp_smoothing(c(100 * cycle, 100 * cycle, 88), "winters", alpha = 0.2, beta = 0.1, gamma = 0.1,
                           init_mode = "manual", init_count = 8, init_level = 100, init_slope = 5,
                           period = 4, type = "multiplicative")
    states <- result$details$states
    near(result$details$initialization$seasonal, cycle)
    near(result$fitted[9], 84)                                  # (S0 + G0) c(-3)
    near(c(states$level[9], states$slope[9]), c(106, 5.1))      # 0.2 x 88/0.8 + 0.8 x 105; 0.1 x 6 + 0.9 x 5
    near(states$seasonal, c(0.1 * 88 / 106 + 0.9 * 0.8, 1.2, 1.4, 0.6))
    stopifnot(round(states$seasonal[1], 4) == 0.803)
    near(result$forecast, 133.32)                               # (S1 + G1) c(-2) = 111.1 x 1.2
  })

  check("Holt by hand: five periods, every state, MAD, MSE and MAPE", {
    y <- c(10, 12, 15, 14, 18)
    result <- pp_smoothing(y, "holt", alpha = 0.5, beta = 0.5, init_mode = "manual",
                           init_count = 1, init_level = 10, init_slope = 2)
    # F2 = 10 + 2 = 12; S2 = .5(12) + .5(12) = 12; G2 = .5(12 - 10) + .5(2) = 2; and so on.
    near(result$fitted[-1], c(12, 14, 16.75, 16.9375))
    near(result$details$states$level, c(10, 12, 14.5, 15.375, 17.46875))
    near(result$details$states$slope, c(2, 2, 2.25, 1.5625, 1.828125))
    near(result$forecast, 19.296875)
    errors <- c(0, -1, 2.75, -1.0625) # Course definition: forecast minus actual.
    near(result$errors[-1], errors)
    near(c(result$metrics$mad, result$metrics$mse), c(1.203125, 2.4228515625))
    near(result$metrics$mape, 100 * mean(abs(errors) / y[-1]))
  })

  check("Winters by hand: additive and multiplicative, the seasonal update uses the new level", {
    pattern <- c(80, 100, 120, 100)
    for (mode in c("manual", "regression")) {   # the flat prefix also gives S = 100, G = 0 by regression
      additive <- pp_smoothing(c(pattern, pattern, 84, 105, 127.5, 108.5), "winters", alpha = 0.5, beta = 0.5,
                               gamma = 0.5, init_mode = mode, init_count = 8, init_level = 100, init_slope = 0, period = 4)
      near(additive$details$initialization$seasonal, c(-20, 0, 20, 0))
      near(c(additive$details$initialization$level, additive$details$initialization$slope), c(100, 0))
      # t = 9: F = 100 + 0 - 20 = 80, S = .5(84 + 20) + .5(100) = 102, G = 1, c1 = .5(84 - 102) + .5(-20) = -19.
      near(additive$fitted[9:12], c(80, 103, 125.5, 108.5))
      near(additive$details$states$level[9:12], c(102, 104, 106.5, 108.5))
      near(additive$details$states$slope[9:12], c(1, 1.5, 2, 2))
      near(additive$details$states$seasonal, c(-19, 0.5, 20.5, 0))
      near(additive$forecast, 91.5)                              # 108.5 + 2 - 19
      near(c(additive$metrics$mad, additive$metrics$mse), c(2, 6))
    }
    multiplicative <- pp_smoothing(c(pattern, pattern, 120, 206.25), "winters", alpha = 0.5, beta = 0.5, gamma = 0.5,
                                   init_mode = "manual", init_count = 8, init_level = 100, init_slope = 0,
                                   period = 4, type = "multiplicative")
    near(multiplicative$details$initialization$seasonal, c(0.8, 1, 1.2, 1))
    # t = 9: F = 80, S = .5(120/.8) + .5(100) = 125, G = 12.5, c1 = .5(120/125) + .5(.8) = .88.
    near(multiplicative$fitted[9:10], c(80, 137.5))
    near(multiplicative$details$states$level[9:10], c(125, 171.875))
    near(multiplicative$details$states$slope[9:10], c(12.5, 29.6875))
    near(multiplicative$details$states$seasonal, c(0.88, 1.1, 1.2, 1))
    near(multiplicative$forecast, 241.875)                       # (171.875 + 29.6875) x 1.2
  })

  trend_data <- list(airmiles = as.numeric(datasets::airmiles), austres = as.numeric(datasets::austres),
                     uspop = as.numeric(datasets::uspop))
  check("Holt equals R's HoltWinters on annual, quarterly and decennial trend data (36 settings)", {
    for (name in names(trend_data)) {
      y <- trend_data[[name]]; n <- length(y)
      for (setting in list(list("manual", 1L), list("regression", 3L), list("regression", 5L), list("manual", 4L))) {
        mode <- setting[[1]]; k <- setting[[2]]
        start <- if (mode == "regression") least_squares(y[seq_len(k)]) else list(level = y[k], slope = (y[k + 1L] - y[1]) / k)
        for (p in list(c(0.3, 0.1), c(0.8, 0.4), c(1, 0))) {
          result <- pp_smoothing(y, "holt", alpha = p[1], beta = p[2], init_mode = mode, init_count = k,
                                 init_level = start$level, init_slope = start$slope)
          initial <- result$details$initialization
          near(c(initial$level, initial$slope), c(start$level, start$slope))
          reference <- hw_reference(y, k, start$level, start$slope, p[1], p[2])
          near(result$fitted[(k + 1L):n], reference$fitted[, "xhat"])
          near(result$forecast, predict(reference, n.ahead = 1L))
          near(result$metrics$mse * (n - k), reference$SSE)
          stopifnot(all(is.na(result$fitted[seq_len(k)])), result$metrics$count == n - k)
        }
      }
    }
  })

  seasonal_data <- list(
    list("AirPassengers", as.numeric(datasets::AirPassengers), 12L, "multiplicative"),
    list("co2", as.numeric(datasets::co2), 12L, "additive"),
    list("UKgas", as.numeric(datasets::UKgas), 4L, "multiplicative"),
    list("nottem", as.numeric(datasets::nottem), 12L, "additive"),
    list("JohnsonJohnson", as.numeric(datasets::JohnsonJohnson), 4L, "multiplicative"))
  check("Winters equals R's HoltWinters on monthly and quarterly data, both seasonal types (40 settings)", {
    for (case in seasonal_data) {
      y <- case[[2]]; f <- case[[3]]; type <- case[[4]]; n <- length(y)
      for (k in c(2L * f, 2L * f + 3L)) {   # the default two cycles, and a prefix that ends mid-cycle
        figure <- hand_figure(y[seq_len(k)], f, type)
        cycle <- rep(figure, length.out = k)
        line <- least_squares(if (type == "additive") y[seq_len(k)] - cycle else y[seq_len(k)] / cycle)
        for (mode in c("regression", "manual")) {
          start <- if (mode == "regression") line else list(level = mean(y[seq_len(k)]), slope = 0.5)
          for (p in list(c(0.3, 0.1, 0.1), c(0.7, 0.2, 0.5))) {
            result <- pp_smoothing(y, "winters", alpha = p[1], beta = p[2], gamma = p[3], init_mode = mode,
                                   init_count = k, init_level = start$level, init_slope = start$slope,
                                   period = f, type = type)
            initial <- result$details$initialization
            near(initial$seasonal, figure)
            near(c(initial$level, initial$slope), c(start$level, start$slope))
            reference <- hw_reference(y, k, start$level, start$slope, p[1], p[2], p[3], figure, f, type)
            near(result$fitted[(k + 1L):n], reference$fitted[, "xhat"])
            near(result$forecast, predict(reference, n.ahead = 1L))
            near(result$metrics$mse * (n - k), reference$SSE)
            residuals <- y[(k + 1L):n] - as.numeric(reference$fitted[, "xhat"])
            near(c(result$metrics$mad, result$metrics$mape), c(mean(abs(residuals)), 100 * mean(abs(residuals) / y[(k + 1L):n])))
          }
        }
      }
    }
  })

  check("The season of the first row moves the labels only; Winters' numbers stay the same", {
    y <- as.numeric(datasets::AirPassengers)
    settings <- list(period = 12, type = "multiplicative", alpha = 0.3, beta = 0.1, gamma = 0.1)
    base <- pp_fit("winters", y, c(settings, start_phase = 1))
    for (phase in c(2, 5, 12)) {
      moved <- pp_fit("winters", y, c(settings, start_phase = phase))
      near(moved$fitted[-(1:24)], base$fitted[-(1:24)]); near(moved$forecast, base$forecast)
    }
  })

  check("Optimized parameters reach the minimum of R's optimizer and of a grid search", {
    cases <- list(list("airmiles", trend_data$airmiles, "holt", 1L, "additive"),
                  list("AirPassengers", as.numeric(datasets::AirPassengers), "winters", 12L, "multiplicative"),
                  list("UKgas", as.numeric(datasets::UKgas), "winters", 4L, "multiplicative"),
                  list("JohnsonJohnson", as.numeric(datasets::JohnsonJohnson), "winters", 4L, "multiplicative"),
                  list("nottem", as.numeric(datasets::nottem), "winters", 12L, "additive"))
    for (case in cases) {
      y <- case[[2]]; holt <- case[[3]] == "holt"; f <- case[[4]]; type <- case[[5]]; n <- length(y)
      result <- pp_smoothing(y, case[[3]], parameter_mode = "auto", period = f, type = type)
      initial <- result$details$initialization; k <- initial$count
      names <- if (holt) c("alpha", "beta") else c("alpha", "beta", "gamma")
      chosen <- unlist(result$parameters[names])
      stopifnot(all(chosen >= 0 & chosen <= 1))
      sse_of <- function(p) textbook(y, k, initial$level, initial$slope, p[1], p[2], if (holt) 0 else p[3],
                                     initial$seasonal, f, type)$sse
      sse <- result$details$optimization_sse
      near(sse, sse_of(chosen)); near(result$metrics$mse * (n - k), sse)
      # R's own optimizer from the same starting states (it starts at alpha = .3, beta = .1, gamma = .1).
      r_best <- hw_reference(y, k, initial$level, initial$slope, NULL, NULL, if (holt) FALSE else NULL, initial$seasonal, f, type)
      if (sse > r_best$SSE * (1 + 1e-6)) stop(sprintf("%s: SSE %.8g is above R's %.8g", case[[1]], sse, r_best$SSE))
      grid <- seq(0, 1, by = if (holt) 0.05 else 0.1)
      points <- as.matrix(if (holt) expand.grid(grid, grid) else expand.grid(grid, grid, grid))
      objective <- function(p) { value <- sse_of(p); if (is.finite(value)) value else 1e100 }
      values <- apply(points, 1L, objective)
      refined <- stats::optim(points[which.min(values), ], objective, method = "L-BFGS-B", lower = 0, upper = 1)
      best <- min(values, refined$value)
      if (sse > best * (1 + 1e-6)) stop(sprintf("%s: SSE %.8g is above the grid search's %.8g", case[[1]], sse, best))
    }
  })

  check("Several periods ahead: course F(1,3), Winters' later quarters and R's predict() up to 30 periods", {
    # Problem 7b: F(1,3) = S1 + 2 G1 = 218 + 2 x 15.30.
    holt <- pp_smoothing(c(200, 230), "holt", alpha = 0.2, beta = 0.1, init_mode = "manual",
                         init_count = 1, init_level = 200, init_slope = 15)
    near(pp_ahead(holt, 3)$Forecast, c(233.3, 248.6, 263.9))
    # Problem 9 continued: (S1 + tau G1) times the factor of each later quarter; only c1 was updated by D1.
    cycle <- c(0.80, 1.20, 1.40, 0.60)
    winters <- pp_smoothing(c(100 * cycle, 100 * cycle, 88), "winters", alpha = 0.2, beta = 0.1, gamma = 0.1,
                            init_mode = "manual", init_count = 8, init_level = 100, init_slope = 5,
                            period = 4, type = "multiplicative")
    near(pp_ahead(winters, 6)$Forecast, (106 + 1:6 * 5.1) * c(1.2, 1.4, 0.6, 0.1 * 88 / 106 + 0.9 * 0.8, 1.2, 1.4))
    # R's HoltWinters, started from the same states, forecasts the same values 10 periods (Holt) or two and a
    # half cycles (Winters) ahead. Shortened series end inside a cycle, so later seasons start mid-cycle.
    for (name in names(trend_data)) {
      y <- trend_data[[name]]; start <- least_squares(y[1:3])
      result <- pp_smoothing(y, "holt", alpha = 0.3, beta = 0.1, init_mode = "regression", init_count = 3)
      near(pp_ahead(result, 10)$Forecast, predict(hw_reference(y, 3L, start$level, start$slope, 0.3, 0.1), n.ahead = 10L))
    }
    for (case in seasonal_data) for (drop in c(0L, 5L)) {
      y <- case[[2]]; y <- y[seq_len(length(y) - drop)]
      f <- case[[3]]; type <- case[[4]]; k <- 2L * f
      figure <- hand_figure(y[seq_len(k)], f, type)
      cycle <- rep(figure, length.out = k)
      line <- least_squares(if (type == "additive") y[seq_len(k)] - cycle else y[seq_len(k)] / cycle)
      result <- pp_smoothing(y, "winters", alpha = 0.3, beta = 0.1, gamma = 0.2, init_mode = "regression",
                             init_count = k, period = f, type = type)
      h <- 2L * f + f %/% 2L
      ahead <- pp_ahead(result, h)
      near(ahead$Forecast, predict(hw_reference(y, k, line$level, line$slope, 0.3, 0.1, 0.2, figure, f, type), n.ahead = h))
      near(ahead$Forecast[1], result$forecast)
    }
  })

  check("Limits: alpha = 0 or 1, gamma = 0, and clear refusals of unusable input", {
    y <- trend_data$airmiles; n <- length(y)
    line <- least_squares(y[1:3])
    still <- pp_smoothing(y, "holt", alpha = 0, beta = 0, init_mode = "regression", init_count = 3)
    near(still$fitted[4:n], line$level + seq_len(n - 3L) * line$slope)   # the initial line, unchanged
    near(still$forecast, line$level + (n - 2L) * line$slope)
    near(still$forecast, textbook(y, 3L, line$level, line$slope, 0, 0)$forecast)
    naive <- pp_smoothing(y, "holt", alpha = 1, beta = 0, init_mode = "regression", init_count = 3)
    near(naive$forecast, y[n] + line$slope)                               # S = D at every period
    gas <- as.numeric(datasets::UKgas)
    fixed <- pp_smoothing(gas, "winters", alpha = 0.4, beta = 0.1, gamma = 0, period = 4, type = "multiplicative")
    near(fixed$details$states$seasonal, fixed$details$initialization$seasonal)
    fails_with(pp_smoothing(gas[1:7], "winters", period = 4), "needs at least 8 observations .*the series has 7")
    fails_with(pp_smoothing(c(5, 7), "holt"), "needs at least 3 observations; the series has 2")
    fails_with(pp_smoothing(gas, "winters", period = 4, init_count = 7), "between 8 and 108")
    fails_with(pp_smoothing(replace(gas, 5, 0), "winters", period = 4, type = "multiplicative"), "strictly positive")
    fails_with(pp_smoothing(gas, "holt", init_mode = "manual"), "^Initial level must be a finite number[.]$")
    fails_with(pp_smoothing(gas, "winters", period = 4, alpha = 1.5), "between 0 and 1")
  })

  check("Course problems 5 and 7 as stated: S0 (and G0) entered before the first demand", {
    # Problem 5: F = 500, D = 540, alpha = 0.25 gives 510. Manual initialization defaults to period 0.
    ses <- pp_smoothing(540, "ses", alpha = 0.25, init_mode = "manual", init_level = 500)
    near(c(ses$fitted, ses$forecast, ses$details$initialization$count), c(500, 510, 0))
    near(c(ses$metrics$mad, ses$metrics$mse), c(40, 1600))
    # Problem 7: S0 = 200, G0 = 15, D1 = 230: F(0,1) = 215, S1 = 218, G1 = 15.30, F(1,2..4).
    holt <- pp_smoothing(230, "holt", alpha = 0.2, beta = 0.1, init_mode = "manual", init_level = 200, init_slope = 15)
    near(c(holt$fitted, holt$details$states$level, holt$details$states$slope), c(215, 218, 15.3))
    near(pp_ahead(holt, 3)$Forecast, c(233.3, 248.6, 263.9))
    # Period 0 with series y is the old placeholder-row form (state at the end of row 1) with any first row.
    y <- as.numeric(datasets::LakeHuron)
    for (method in c("ses", "holt")) {
      zero <- pp_smoothing(y, method, alpha = 0.3, beta = 0.2, init_mode = "manual", init_count = 0,
                           init_level = 579, init_slope = -0.02)
      shifted <- pp_smoothing(c(-1e6, y), method, alpha = 0.3, beta = 0.2, init_mode = "manual", init_count = 1,
                              init_level = 579, init_slope = -0.02)
      near(zero$fitted, shifted$fitted[-1]); near(zero$forecast, shifted$forecast)
      near(unlist(zero$metrics[c("mad", "mse", "mape")]), unlist(shifted$metrics[c("mad", "mse", "mape")]))
      near(pp_ahead(zero, 5)$Forecast, pp_ahead(shifted, 5)$Forecast)
      # R's HoltWinters started at the same S0 (and G0) before the first value gives the same path.
      reference <- if (method == "ses") stats::HoltWinters(c(579, y), alpha = 0.3, beta = FALSE, gamma = FALSE, l.start = 579) else
        stats::HoltWinters(c(579 + 0.02, 579, y), alpha = 0.3, beta = 0.2, gamma = FALSE, l.start = 579, b.start = -0.02)
      near(zero$forecast, predict(reference, 1))
    }
    # Regression still needs three observations and Winters two cycles; optimization works from period 0.
    fails_with(pp_smoothing(1:2, "ses", init_count = 0), "at least 3")
    fails_with(pp_smoothing(as.numeric(datasets::UKgas), "winters", period = 4, init_mode = "manual",
                            init_count = 0, init_level = 100, init_slope = 0), "between 8 and 108")
    auto <- pp_smoothing(y, "ses", parameter_mode = "auto", init_mode = "manual", init_level = 579)
    grid <- vapply(seq(0, 1, by = 0.001), function(a) {
      fit <- pp_smoothing(y, "ses", alpha = a, init_mode = "manual", init_level = 579)$fitted
      sum((y - fit)^2)
    }, numeric(1))
    if (sum((y - auto$fitted)^2) > min(grid) * (1 + 1e-9)) stop("optimized alpha is worse than the grid")
  })

  cat(sprintf("\n%d passed, %d failed\n", passed, failed))
  if (failed) quit(status = 1L)
})
