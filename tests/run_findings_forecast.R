# Findings B33, B43, B44, B45, B48 and B49: forecasting and the comparison of methods.
# The screens are read with shiny::testServer; tests/browser/findings.test.js checks the same pages in a browser.
where <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])))
source(file.path(where, "findings_helper.R"))
app <- findings_app()

falling <- c(30, 28, 27, 23, 24, 21, 18, 17, 15, 12)
bundle <- function(y, calendar = "period", upload = "a", name = "Demand") shiny::reactiveVal(list(y = y, name = name,
  labels = as.character(seq_along(y)), future = as.character(length(y) + 1:60), calendar = calendar, upload = upload))
quietly <- function(expr) suppressWarnings(suppressMessages(expr))

# ---- B33: the equation on the screen gives the forecast of the model ----
# Reads the equation as text and works it out by hand: e(t) of the next period is 0, earlier ones are the residuals
# of the model. The definition after "where" turns the differenced series back into demand.
by_equation <- function(text, y, residuals) {
  text <- gsub("\u2212", "-", text)
  parts <- strsplit(text, ", where ", fixed = TRUE)[[1L]]
  n <- length(y)
  as_code <- function(side) parse(text = gsub("([0-9])\\s+([DUVWe]\\()", "\\1 * \\2", side))[[1L]]
  side <- function(equation) trimws(sub("^[^=]*=", "", equation))
  left <- substr(trimws(parts[1L]), 1L, 1L)
  definitions <- if (length(parts) > 1L) strsplit(parts[2L], " and ", fixed = TRUE)[[1L]] else character()
  next_value <- function(x) {
    values <- c(y, x)
    space <- new.env(parent = baseenv())
    space$D <- function(i) values[i]
    space$e <- function(i) if (i > n) 0 else residuals[i]
    for (definition in rev(definitions)) local({
      name <- substr(trimws(definition), 1L, 1L); body <- as_code(side(definition))
      assign(name, function(i) eval(body, list(t = i), space), envir = space)
    })
    c(series = get(left, space)(n + 1L), equation = eval(as_code(side(parts[1L])), list(t = n + 1L), space))
  }
  # The differenced series is next demand plus known values, so one evaluation at 0 gives the rest.
  zero <- next_value(0)
  unname(zero[["equation"]] - zero[["series"]])
}
course <- function(fit) fit$details$course
equation_gives <- function(fit, tolerance = 1e-4) {
  model <- fit$details$model
  same(by_equation(course(fit)$equation, fit$actual, as.numeric(stats::residuals(model))), fit$forecast, tolerance)
}

check("B33 a negative constant keeps its sign: U(t) = -2 + e(t) gives 12 - 2 = 10", {
  fit <- pp_box_jenkins(falling, "arima", 0L, 1L, 0L, TRUE)
  same(fit$forecast, 10)
  same(course(fit)$equation, "U(t) = -2 + e(t), where U(t) = D(t) - D(t-1)")
  same(course(fit)$table$Value, -2)
  equation_gives(fit)
})
check("B33 Auto ARIMA shows the same equation for the same model", {
  fit <- pp_box_jenkins(falling, "auto_arima")
  same(fit$details$model_name, "ARIMA(0,1,0)")
  same(course(fit)$equation, "U(t) = -2 + e(t), where U(t) = D(t) - D(t-1)")
})
check("B33 the mirrored series keeps a positive constant without a plus sign", {
  fit <- pp_box_jenkins(rev(falling), "arima", 0L, 1L, 0L, TRUE)
  same(course(fit)$equation, "U(t) = 2 + e(t), where U(t) = D(t) - D(t-1)")
  equation_gives(fit)
})
check("B33 a negative mean without differences keeps its sign", {
  fit <- pp_box_jenkins(falling - 100, "arima", 0L, 0L, 0L, TRUE)
  same(course(fit)$equation, "D(t) = -78.5 + e(t)")
  equation_gives(fit)
})
check("B33 a model without a constant shows none", {
  same(course(pp_box_jenkins(falling, "arima", 0L, 1L, 0L, FALSE))$equation, "U(t) = e(t), where U(t) = D(t) - D(t-1)")
  same(course(pp_box_jenkins(falling, "arima", 0L, 0L, 0L, FALSE))$equation, "D(t) = e(t)")
  # A constant is never used with two differences, even when it is allowed.
  same(course(pp_box_jenkins(falling, "arima", 0L, 2L, 0L, TRUE))$equation,
       "V(t) = e(t), where V(t) = U(t) - U(t-1) and U(t) = D(t) - D(t-1)")
})
check("B33 a zero constant is written 0, never -0", {
  zero <- pp_box_jenkins(falling - mean(falling), "arima", 0L, 0L, 0L, TRUE)
  for (value in c(0, -0, 1e-17, -1e-17)) {
    model <- zero$details$model
    model$coef[["intercept"]] <- value
    shown <- pp_course_notation(model)
    same(shown$equation, "D(t) = 0 + e(t)")
    same(formatC(shown$table$Value, format = "f", digits = 6), "0.000000")
  }
  level <- pp_box_jenkins(c(5, 9, 4, 8, 6, 5), "arima", 0L, 1L, 0L, TRUE)
  has(course(level)$equation, "U(t) = 0 + e(t)")
  # A small constant that is not rounding noise stays.
  model <- zero$details$model; model$coef[["intercept"]] <- -0.0004
  has(pp_course_notation(model)$equation, "D(t) = -0.0004 + e(t)")
})
check("B33 a zero coefficient of an earlier error is not written as -0", {
  model <- pp_box_jenkins(falling, "arima", 0L, 1L, 1L, TRUE)$details$model
  model$coef[["ma1"]] <- 0
  same(formatC(pp_course_notation(model)$table$Value[2L], format = "f", digits = 6), "0.000000")
})
check("B33 equation and forecast agree for AR, MA, ARMA and differenced models of both signs", {
  set.seed(75); compared <- 0L
  for (way in c(-1, 1)) for (order in list(c(1, 0, 0), c(2, 0, 0), c(0, 0, 1), c(0, 0, 2), c(1, 0, 1), c(1, 1, 0), c(0, 1, 1), c(1, 1, 1), c(0, 2, 1))) for (constant in c(TRUE, FALSE)) {
    noise <- as.numeric(stats::arima.sim(list(ar = 0.4, ma = 0.3), 90))
    # Without a constant the series moves around 0. A moving average of a series far from 0 would sit at the edge of
    # its range, where the errors of the model depend on the start of the series and no short equation repeats them.
    y <- if (order[2] == 0) way * 20 * constant + noise else if (order[2] == 1) cumsum(way * 1.5 + noise) else cumsum(cumsum(noise))
    fit <- tryCatch(pp_box_jenkins(y, "arima", order[1], order[2], order[3], constant), error = function(e) NULL)
    if (!is.null(fit)) { equation_gives(fit, 1e-4); compared <- compared + 1L }
  }
  if (compared < 34L) stop(sprintf("only %d models could be compared", compared))
})
check("B33 seasonal factors, regular factors and a negative constant multiply out to the same forecast", {
  set.seed(4)
  for (way in c(-1, 1)) {
    y <- stats::ts(way * 50 + rep(c(6, -2, 3, -7), 30) + as.numeric(stats::arima.sim(list(ar = 0.5), 120)), frequency = 4)
    for (orders in list(list(c(1, 0, 0), c(1, 0, 0)), list(c(0, 0, 1), c(0, 0, 1)), list(c(1, 0, 1), c(1, 0, 0)), list(c(1, 0, 0), c(0, 1, 1)))) {
      model <- forecast::Arima(y, order = orders[[1L]], seasonal = orders[[2L]], include.constant = TRUE, method = "ML")
      shown <- pp_course_notation(model)
      same(by_equation(shown$equation, as.numeric(y), as.numeric(stats::residuals(model))), as.numeric(forecast::forecast(model, h = 1)$mean), 2e-3)
      has(shown$equation, if (way * shown$table$Value[1L] / abs(shown$table$Value[1L]) > 0) "= " else "= -")
    }
  }
})
method_screen <- function(method, y, inputs, read) {
  out <- NULL
  quietly(shiny::testServer(forecasting_method_server, args = list(method = method, data_bundle = bundle(y)), {
    do.call(session$setInputs, c(inputs, list(horizon = 1)))
    session$setInputs(run = 1); session$flushReact()
    out <<- read(output)
  }))
  out
}
arima_inputs <- function(p, d, q, constant) list(p = p, d = d, q = q, include_constant = constant)
check("B33 the page shows the minus sign next to the forecast 10", {
  for (case in list(list("arima", arima_inputs(0, 1, 0, TRUE)),
                    list("auto_arima", list(max_p = 5, max_q = 5, include_constant = TRUE, search_mode = "thorough", seasonal_search = FALSE)))) {
    seen <- method_screen(case[[1L]], falling, case[[2L]], function(output) list(answer = html_of(output$result_summary),
      equation = paste(unlist(lapply(c("course_equation", "course_notation", "course"), function(id) tryCatch(html_of(output[[id]]), error = function(e) ""))), collapse = " ")))
    has(seen$equation, "U(t) = -2 + e(t)")
  }
})

# ---- B43: the total order of Auto ARIMA stays within the limit on the screen ----
series <- utils::read.csv(file.path(app$fixtures, "order_series.csv"))$demand
total_order <- function(fit) sum(unlist(fit$parameters[intersect(c("p", "q", "P", "Q"), names(fit$parameters))]))
within_limits <- function(fit, max_p = 5, max_q = 5, seasonal = FALSE) {
  if (total_order(fit) > fit$parameters$Maximum_total_order) stop(sprintf("total order %d is above %d", total_order(fit), fit$parameters$Maximum_total_order))
  if (fit$parameters$p > max_p || fit$parameters$q > max_q) stop("p or q is above its own limit")
  if (!seasonal && sum(unlist(fit$parameters[intersect(c("P", "D", "Q"), names(fit$parameters))])) > 0) stop("a seasonal part was used")
  order <- forecast::arimaorder(fit$details$model)
  same(unlist(fit$parameters[names(order)]), order)
}
check("B43 Stepwise keeps p + q within 5 and says which search found the model", {
  fit <- pp_box_jenkins(series, "auto_arima", search_mode = "fast")
  within_limits(fit)
  has(fit$parameters$Search, "horough")
  has(fit$warnings, "outside the limits")
})
check("B43 Thorough stays within the limit and adds no note", {
  fit <- pp_box_jenkins(series, "auto_arima", search_mode = "thorough")
  within_limits(fit)
  lacks(fit$warnings, "outside the limits")
})
check("B43 Stepwise that stays within the limit is kept as it is", {
  fit <- pp_box_jenkins(falling, "auto_arima", search_mode = "fast")
  within_limits(fit)
  has(fit$parameters$Search, "tepwise"); lacks(fit$parameters$Search, "horough")
  lacks(fit$warnings, "outside the limits")
})
check("B43 largest p or largest q of 0 is kept in both searches", {
  for (search in c("fast", "thorough")) {
    within_limits(pp_box_jenkins(series, "auto_arima", max_p = 0L, search_mode = search), max_p = 0)
    within_limits(pp_box_jenkins(series, "auto_arima", max_q = 0L, search_mode = search), max_q = 0)
  }
})
check("B43 a seasonal search counts the seasonal orders too", {
  y <- as.numeric(datasets::AirPassengers)[1:60]
  within_limits(pp_box_jenkins(y, "auto_arima", period = 12L, seasonal_search = TRUE, search_mode = "fast"), seasonal = TRUE)
  within_limits(pp_box_jenkins(y, "auto_arima", period = 12L, seasonal_search = FALSE, search_mode = "fast"))
})
# A controlled answer of the forecast package: the first search returns the model given here.
with_search <- function(first, second, code) {
  real <- forecast::auto.arima
  calls <- character()
  fake <- function(..., stepwise = TRUE) { calls <<- c(calls, if (stepwise) "fast" else "thorough"); if (stepwise) first() else second() }
  utils::assignInNamespace("auto.arima", fake, "forecast")
  on.exit(utils::assignInNamespace("auto.arima", real, "forecast"))
  force(code)
  calls
}
fixed <- function(p, q, y = series) function() forecast::Arima(stats::ts(y), order = c(p, 0, q), method = "ML")
check("B43 an answer above the limit is searched again, and its orders are not cut", {
  fit <- NULL
  calls <- with_search(fixed(4, 2), fixed(1, 1), fit <- pp_box_jenkins(series, "auto_arima", search_mode = "fast"))
  same(calls, c("fast", "thorough"))
  same(c(fit$parameters$p, fit$parameters$q), c(1, 1))
  same(stats::coef(fit$details$model), stats::coef(fixed(1, 1)()))
})
check("B43 p above its own limit is searched again", {
  fit <- NULL
  calls <- with_search(fixed(3, 0), fixed(1, 0), fit <- pp_box_jenkins(series, "auto_arima", max_p = 2L, search_mode = "fast"))
  same(calls, c("fast", "thorough"))
  same(fit$parameters$p, 1)
})
check("B43 the calculation stops when no search stays within the limit", {
  text <- ""
  with_search(fixed(4, 2), fixed(3, 3), text <- message_of(pp_box_jenkins(series, "auto_arima", search_mode = "fast")))
  has(text, "no ARIMA model within the limits")
  with_search(fixed(4, 2), function() stop("No suitable ARIMA model found"), text <- message_of(pp_box_jenkins(series, "auto_arima", search_mode = "fast")))
  has(text, "no ARIMA model within the limits")
  with_search(fixed(1, 1), fixed(4, 2), text <- message_of(pp_box_jenkins(series, "auto_arima", search_mode = "thorough")))
  has(text, "no ARIMA model within the limits")
})
check("B43 Compare methods uses a model within the limit and names the search", {
  result <- quietly(pp_compare_methods(c(series, 500, 501), 2L))
  chosen <- result$inputs$auto_arima
  if (chosen$p + chosen$q > 5) stop(sprintf("compared ARIMA(%d, %d, %d)", chosen$p, chosen$d, chosen$q))
  calls <- with_search(function() fixed(4, 2, head(series, 60))(), function() fixed(1, 1, head(series, 60))(), {
    result <- quietly(pp_compare_methods(head(series, 62), 2L))
  })
  same(calls, c("fast", "thorough"))
  has(result$table$Settings[result$table$id == "auto_arima"], "ARIMA(1, 0, 1)")
  has(result$table$Settings[result$table$id == "auto_arima"], "thorough")
})

# ---- B44: hidden periods do not change what the app suggests ----
shared <- c(80, 77, 90, 84, 74, 82, 62, 59, 71, 63, 62, 62, 94, 79, 61, 98)
first_end <- c(86, 82, 57, 69); second_end <- c(86, 64, 88, 95)
# One comparison screen with a browser that answers: every value the server selects comes back as an input.
compare_screen <- function(data, code, inputs = list(holdout = 4, period = 1, start_phase = 1, type = "multiplicative"), opened = NULL) {
  code <- substitute(code); caller <- parent.frame()
  seen <- new.env()
  quietly(shiny::testServer(forecast_compare_server, args = list(data_bundle = data, open_method = function(id, settings) opened <<- list(id, settings)),
    session = recording_session(seen), {
    answer <- function() {
      for (round in 1:4) {
        session$flushReact()
        sent <- get0("messages", seen, inherits = FALSE)
        assign("messages", NULL, envir = seen)
        values <- list()
        for (item in sent) if (!is.null(item$message$value)) values[[sub("^.*-", "", item$id)]] <- as.numeric(item$message$value)
        if (length(values)) do.call(session$setInputs, values)
      }
    }
    press <- function() { session$setInputs(run = (if (is.null(input$run)) 0 else input$run) + 1); answer() }
    do.call(session$setInputs, inputs); answer()
    eval(code, list2env(list(session = session, input = input, output = output, answer = answer, press = press, seen = seen, ready = ready, state = state), parent = caller))
  }))
}
check("B44 two series with the same visible part get the same season, methods and forecasts", {
  results <- lapply(list(first_end, second_end), function(end) {
    got <- NULL
    compare_screen(bundle(c(shared, end)), { press(); got <<- list(period = input$period, value = ready()) })
    got
  })
  same(results[[1L]]$period, results[[2L]]$period)
  same(sort(results[[1L]]$value$table$id), sort(results[[2L]]$value$table$id))
  for (id in results[[1L]]$value$table$id) same(results[[1L]]$value$forecasts[[id]], results[[2L]]$value$forecasts[[id]])
  if (isTRUE(all.equal(results[[1L]]$value$table$MAD, results[[2L]]$value$table$MAD))) stop("the errors should still differ")
})
check("B44 editing hidden values keeps the suggestion, and hiding more or fewer periods makes a new one", {
  y <- c(rep(c(10, 20, 30, 40), 6) + seq_len(24) / 10, rep(c(5, 50, 5), 4))
  data <- bundle(y)
  compare_screen(data, {
    session$setInputs(holdout = 12); answer()
    same(input$period, 4)
    now <- data(); now$y[30:36] <- c(900, 1, 800, 2, 700, 3, 600); data(now); answer()
    same(input$period, 4)
    session$setInputs(holdout = 4); answer()
    visible <- pp_guess_season(utils::head(data()$y, -4))
    same(input$period, if (is.na(visible)) 1 else visible)
    session$setInputs(holdout = 12); answer()
    same(input$period, 4)
  })
})
check("B44 a season typed by the user stays when the hidden periods or cells change", {
  data <- bundle(rep(c(10, 20, 30, 40), 8) + seq_len(32) / 10)
  compare_screen(data, {
    same(input$period, 4)
    session$setInputs(period = 8); answer()
    session$setInputs(holdout = 6); answer()
    now <- data(); now$y[32] <- 500; data(now); answer()
    same(input$period, 8)
    # Typing the suggested number again is still the user's choice.
    session$setInputs(period = 4); answer()
    now$y[1:28] <- rep(c(5, 9, 1, 7, 3, 20, 2), 4); data(now); answer()
    same(input$period, 4)
    # A new file starts from its own suggestion.
    now$upload <- "b"; data(now); answer()
    same(input$period, 7)
  })
})
check("B44 a calendar season does not depend on the hidden periods", {
  months <- bundle(rep(c(5, 9, 1), 12), calendar = "month")
  compare_screen(months, {
    same(input$period, 12)
    session$setInputs(holdout = 9); answer()
    same(input$period, 12)
  })
  compare_screen(bundle(rep(c(5, 9, 1), 12), calendar = "year"), same(input$period, 1))
})
check("B44 too few visible periods give no suggestion", {
  compare_screen(bundle(rep(c(1, 9), 5)), { session$setInputs(holdout = 3); answer(); same(input$period, 1) })
})
check("B44 the chosen method is still opened with its season and searches all periods again", {
  settings <- pp_compare_open("winters", list(parameter_mode = "manual", alpha = 0.1, beta = 0.1, gamma = 0.1, period = 4L, start_phase = 1L, season_type = "additive"))
  same(settings$parameter_mode, "auto"); same(settings$period, 4)
})

# ---- B45: what a model with p = d = q = 0 forecasts ----
summary_of <- function(y, inputs, method = "arima") method_screen(method, y, inputs, function(output) list(summary = html_of(output$model_summary),
  answer = html_of(output$result_summary)))
check("B45 without a mean the page says every forecast is 0", {
  text <- summary_of(falling, arima_inputs(0, 0, 0, FALSE))$summary
  has(text, "every forecast is 0")
  lacks(text, "every forecast is the average")
  fit <- pp_box_jenkins(falling, "arima", 0L, 0L, 0L, FALSE)
  same(pp_ahead(fit, 3L)$Forecast, c(0, 0, 0))
})
check("B45 with a mean the page names the average 21.5", {
  text <- summary_of(falling, arima_inputs(0, 0, 0, TRUE))$summary
  has(text, "average of the series"); has(text, "21.5")
  same(pp_ahead(pp_box_jenkins(falling, "arima", 0L, 0L, 0L, TRUE), 3L)$Forecast, rep(21.5, 3L))
})
check("B45 a series around 0 with a mean keeps the average text", {
  text <- summary_of(falling - 21.5, arima_inputs(0, 0, 0, TRUE))$summary
  has(text, "average of the series")
  lacks(text, "left it out")
})
check("B45 a mean that was allowed but not used is not described as the average", {
  set.seed(8); y <- round(stats::rnorm(60), 2); y <- y - mean(y)
  fit <- pp_box_jenkins(y, "auto_arima")
  same(c(fit$parameters$p, fit$parameters$d, fit$parameters$q), c(0, 0, 0)); same(length(stats::coef(fit$details$model)), 0)
  text <- summary_of(y, list(max_p = 5, max_q = 5, include_constant = TRUE, search_mode = "thorough", seasonal_search = FALSE), "auto_arima")$summary
  has(text, "every forecast is 0"); has(text, "allowed"); lacks(text, "every forecast is the average")
})
check("B45 a seasonal model with p = d = q = 0 is not called a model without a pattern", {
  set.seed(5)
  y <- 100 + rep(c(30, -10, 15, -35), 15) + stats::rnorm(60, sd = 0.5)
  inputs <- list(max_p = 0, max_q = 0, include_constant = TRUE, search_mode = "thorough", seasonal_search = TRUE, period = 4, start_phase = 1)
  fit <- pp_box_jenkins(y, "auto_arima", max_p = 0L, max_q = 0L, period = 4L, seasonal_search = TRUE)
  same(fit$parameters$p + fit$parameters$d + fit$parameters$q, 0)
  if (sum(unlist(fit$parameters[c("P", "D", "Q")])) == 0) stop("the example needs a seasonal model")
  text <- summary_of(y, inputs, "auto_arima")$summary
  lacks(text, "no usable pattern"); lacks(text, "every forecast is")
  has(text, "seasonal")
})
check("B45 other models get no such sentence", {
  text <- summary_of(falling, arima_inputs(0, 1, 0, TRUE))$summary
  lacks(text, "every forecast is")
})

# ---- B48: automatic weights can be typed back ----
weekly <- c(33, 31, 17, 40, 43, 41, 21, 30, 48, 35, 47, 50)
# The page reads the text box the same way: pieces between commas.
typed_back <- function(y, shown, n) pp_weighted_average(y, n, suppressWarnings(as.numeric(trimws(strsplit(shown, ",", fixed = TRUE)[[1L]]))), "manual")
check("B48 the weights shown for the example can be entered and give the same forecast", {
  auto <- pp_weighted_average(weekly, 3L, mode = "auto")
  shown <- auto$parameters$Weights_most_recent_first
  values <- as.numeric(strsplit(shown, ",")[[1L]])
  same(length(values), 3)
  same(sum(round(values * 1e6)), 1e6)
  again <- typed_back(weekly, shown, 3L)
  same(again$forecast, auto$forecast, 1e-5)
  # The calculation itself keeps the full precision.
  same(auto$details$weights, pp_best_weights(weekly, 3L), 1e-15)
  same(auto$forecast, sum(pp_best_weights(weekly, 3L) * c(50, 47, 35)), 1e-12)
})
check("B48 N = 1 to 10: the shown weights keep count, order, zeros and the sum 1", {
  set.seed(48)
  for (n in 1:10) for (round in 1:6) {
    y <- round(stats::runif(40, 5, 500), sample(0:2, 1))
    auto <- pp_weighted_average(y, n, mode = "auto")
    shown <- auto$parameters$Weights_most_recent_first
    values <- as.numeric(strsplit(shown, ",")[[1L]])
    same(length(values), n)
    if (any(abs(values - auto$details$weights) > 1.01e-6) || any(values < 0)) stop(sprintf("N = %d: %s", n, shown))
    if (any(values[auto$details$weights == 0] != 0)) stop("a zero weight is shown above 0")
    same(typed_back(y, shown, n)$forecast, auto$forecast, 1e-5)
  }
})
check("B48 one dominant weight, equal weights and very small weights", {
  rising <- typed_back(1:20, pp_weighted_average(1:20, 4L, mode = "auto")$parameters$Weights_most_recent_first, 4L)
  same(rising$parameters$Weights_most_recent_first, "1, 0, 0, 0")
  for (weights in list(rep(1 / 3, 3), rep(1 / 7, 7), c(1 - 2e-9, 1e-9, 1e-9), c(0.999999, 5e-7, 5e-7), c(0.5, 0.5))) for (digits in c(3L, 6L)) {
    shown <- pp_weight_text(weights, digits)
    values <- as.numeric(strsplit(shown, ",")[[1L]])
    same(length(values), length(weights)); same(sum(round(values * 10^digits)), 10^digits)
    if (any(abs(values - weights) > 1.01 * 10^-digits)) stop(shown)
  }
})
check("B48 wrong manual weights are still refused", {
  for (weights in list(c(0.5, 0.6, -0.1), c(0.5, 0.5), c(0.4, 0.3, 0.2, 0.1), c(0.5, 0.3, 0.3), c(0.5, NA, 0.5), c(0.532626, 0.00586074, 0.461514)))
    has(message_of(pp_weighted_average(weekly, 3L, weights, "manual")), "sum is 1")
})
check("B48 the page accepts the weights it shows", {
  auto <- NULL; text <- NULL; manual <- NULL
  quietly(shiny::testServer(forecasting_method_server, args = list(method = "weighted_average", data_bundle = bundle(weekly)), {
    session$setInputs(parameter_mode = "auto", n = 3, weights = "0.5, 0.3, 0.2", horizon = 1)
    session$setInputs(run = 1); session$flushReact()
    auto <<- ready()$forecast
    table <- gsub("<[^>]*>", "|", output$parameters)
    text <<- regmatches(table, regexpr("[0-9.]+(, [0-9.]+){2}", table))
    session$setInputs(parameter_mode = "manual", weights = text); session$setInputs(run = 2); session$flushReact()
    manual <<- if (is.null(ready())) outcome()$error else ready()$forecast
  }))
  if (is.character(manual)) stop(manual)
  same(manual, auto, 1e-5)
})
check("B48 the comparison uses and shows the same three-decimal weights", {
  result <- quietly(pp_compare_methods(weekly, 2L))
  shown <- result$table$Settings[result$table$id == "weighted_average"]
  text <- sub("^.*weights ", "", shown)
  same(result$inputs$weighted_average$weights, text)
  same(typed_back(utils::head(weekly, -2), text, 3L)$forecast, result$forecasts$weighted_average[1L])
  best <- pp_best_weights(utils::head(weekly, -2), 3L)
  if (any(abs(as.numeric(strsplit(text, ",")[[1L]]) - best) > 0.00101)) stop("the typed weights are not the rounded optimum")
  same(pp_compare_open("weighted_average", result$inputs$weighted_average)$parameter_mode, "auto")
})

# ---- B49: one limit for the number of hidden periods ----
check("B49 the limit is a third of the series, at least 1 and never more than 60", {
  for (case in list(c(179, 59), c(180, 60), c(182, 60), c(183, 60), c(300, 60), c(12, 4), c(5, 1), c(3, 1), c(1, 1), c(0, 1))) same(pp_holdout_limit(case[1L]), case[2L])
})
check("B49 183 observations: 60 works, 61 is refused before any method runs", {
  y <- rep(10, 183)
  same(quietly(pp_compare_methods(y, 60L))$holdout, 60)
  ran <- FALSE
  real <- pp_fit; assign("pp_fit", function(...) { ran <<- TRUE; real(...) }, envir = globalenv())
  text <- tryCatch(message_of(pp_compare_methods(y, 61L)), finally = assign("pp_fit", real, envir = globalenv()))
  has(text, "60"); lacks(text, "longer series"); lacks(text, "61")
  if (ran) stop("the methods ran before the limit was checked")
})
check("B49 one below, at and one above the limit for 179, 180, 182 and 300 observations", {
  # Only the limit is tested here, so the methods are replaced by a fast one.
  real <- pp_fit; on.exit(assign("pp_fit", real, envir = globalenv()))
  assign("pp_fit", function(method, y, params = list()) { if (method != "moving_average") pp_stop("left out"); real(method, y, list(parameter_mode = "manual", n = 3L)) }, envir = globalenv())
  for (case in list(c(179, 59), c(180, 60), c(182, 60), c(300, 60))) {
    y <- 100 + seq_len(case[1L]) %% 5
    for (hide in case[2L] - 1:0) same(pp_compare_methods(y, hide)$holdout, hide)
    has(message_of(pp_compare_methods(y, case[2L] + 1)), as.character(case[2L]))
  }
})
check("B49 zero, a fraction, an empty box, a short and an empty series are refused clearly", {
  for (hide in list(0, 2.5, NA_real_, -1, NULL)) has(message_of(pp_compare_methods(as.numeric(weekly), hide)), "from 1 to 4")
  has(message_of(pp_compare_methods(numeric(), 1)), "non-empty")
  text <- message_of(pp_compare_methods(c(5, 6), 2)); has(text, "1"); lacks(text, "longer series")
})
check("B49 the box carries the limit of the data", {
  data <- bundle(rep(c(10, 12, 14), 61))
  compare_screen(data, {})
  seen <- new.env()
  quietly(shiny::testServer(forecast_compare_server, args = list(data_bundle = data), session = recording_session(seen), {
    session$setInputs(holdout = 4, period = 1, start_phase = 1, type = "multiplicative"); session$flushReact()
  }))
  limits <- unlist(lapply(seen$messages, function(item) if (grepl("holdout$", item$id)) item$message$max))
  if (!length(limits)) stop("the box never received a limit")
  same(as.numeric(utils::tail(limits, 1L)), 60)
})
check("B49 with an invalid number the old ranking and the open button cannot be used", {
  opened <- NULL
  data <- bundle(as.numeric(weekly))
  quietly(shiny::testServer(forecast_compare_server, args = list(data_bundle = data, open_method = function(...) opened <<- list(...)), {
    session$setInputs(holdout = 4, period = 1, start_phase = 1, type = "multiplicative", run = 1); session$flushReact()
    has(html_of(output$answer), "lowest MAD")
    session$setInputs(holdout = 5); session$flushReact()
    text <- html_of(output$answer)
    lacks(text, "lowest MAD"); lacks(text, "Use this method"); has(text, "from 1 to 4")
    session$setInputs(open = 1); session$flushReact()
    session$setInputs(run = 2, open = 2); session$flushReact()
    has(html_of(output$answer), "from 1 to 4")
    if (!is.null(opened)) stop("the method was opened")
    # Back to a valid number: the message about the limit goes away and the user is asked to compare again.
    session$setInputs(holdout = 3); session$flushReact()
    lacks(html_of(output$answer), "from 1 to 4")
    session$setInputs(run = 3); session$flushReact()
    has(html_of(output$answer), "on the last 3 periods")
  }))
})
check("B49 the forecast horizon keeps its own rule of at least 12 periods", {
  same(pp_ahead_limit(5), 12); same(pp_ahead_limit(40), 40); same(pp_ahead_limit(300), 60)
})
findings_finish()
