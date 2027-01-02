# How each method extends its forecast beyond the next period (shown under the periods-ahead input).
pp_ahead_help <- function(method) {
  rule <- switch(method,
    moving_average = , weighted_average = "A moving average gives the same forecast for every later period.",
    ses = "Simple exponential smoothing gives the same forecast for every later period: F(t, t+\u03c4) = S(t).",
    holt = "Holt's method extends the trend: F(t, t+\u03c4) = S(t) + \u03c4G(t).",
    winters = paste("Winters' method extends the trend and restores the season of period t+\u03c4:",
      "F(t, t+\u03c4) = (S(t) + \u03c4G(t)) \u00d7 c(t+\u03c4\u2212N) for \u03c4 \u2264 N, and later periods reuse the latest factor of the same season.",
      "Additive seasonality adds the seasonal component instead."),
    seasonal_factors = "Quick and Dirty multiplies the deseasonalized level by the factor of the season of period t+\u03c4.",
    decomposition = "The trend line of the deseasonalized data is extended \u03c4 periods, then the seasonal component of period t+\u03c4 is restored.",
    "The fitted model gives the multi-step forecasts and their 95% intervals.")
  paste("Forecasts F(t, t+\u03c4) are made at the last observation t and use no later data.", rule)
}

pp_box_ids <- c("arima", "auto_arima")

# A small "?" that opens a longer explanation.
pp_help <- function(...) shiny::tags$details(class = "pp-q",
  shiny::tags$summary("?", "aria-label" = "Show explanation"), shiny::div(...))

pp_more <- function(title, ..., open = FALSE) {
  box <- shiny::tags$details(class = "pp-more", shiny::tags$summary(title), ...)
  if (open) shiny::tagAppendAttributes(box, open = "open") else box
}

forecasting_method_controls <- function(ns, method) {
  when <- function(field, value, ...) shiny::conditionalPanel(sprintf("input['%s'] == '%s'", ns(field), value), ...)
  season_length <- shiny::numericInput(ns("period"), "Season length", 4, min = 2, step = 1)
  start_season <- shiny::numericInput(ns("start_phase"), "Season of the first observation", 1, min = 1, step = 1)
  season_help <- pp_help("Season length is the number of periods in one cycle: 4 for quarters, 12 for months.",
    "With a date column it starts from the calendar interval of the data. Otherwise the app suggests the length at which the series repeats most clearly; check it against what you know.",
    "Season of the first observation gives the first row's place in that cycle.")
  season_type <- shiny::selectInput(ns("season_type"), "Seasonality",
    c("Multiplicative" = "multiplicative", "Additive (added by Group 75)" = "additive"))
  switch(method,
    moving_average = shiny::tagList(
      shiny::radioButtons(ns("parameter_mode"), "Number of past periods N", c("Enter N" = "manual", "Find the lowest MSE" = "auto")),
      when("parameter_mode", "manual", shiny::numericInput(ns("n"), "N", 3, min = 1, step = 1)),
      when("parameter_mode", "auto", shiny::numericInput(ns("search_max"), "Largest N to try", NA, min = 1, step = 1),
        pp_help("Leave it blank to try up to half of the observations. All windows are scored on the same periods. Equal MSE selects the smaller N."))),
    weighted_average = shiny::tagList(
      shiny::numericInput(ns("n"), "Number of past periods N", 3, min = 1, step = 1),
      shiny::radioButtons(ns("parameter_mode"), "Weights", c("Enter weights" = "manual", "Find the lowest MSE" = "auto")),
      when("parameter_mode", "manual", shiny::textInput(ns("weights"), "Weights, newest period first", "0.5, 0.3, 0.2"),
        pp_help("Enter N non-negative weights separated by commas. Their sum must be 1.")),
      when("parameter_mode", "auto", pp_help(sprintf(paste("Finds the non-negative weights summing to 1 with the lowest one-step MSE (N up to %d).",
        "The search tries every combination of the N periods, and each extra period doubles the work, so it stops at %d. Weights entered by hand have no such limit.",
        "A longer window can only lower this fitted MSE, so N stays your choice."), pp_wma_search_max, pp_wma_search_max)))),
    seasonal_factors = shiny::tagList(season_length, start_season, season_help),
    decomposition = shiny::tagList(season_length, season_type, pp_more("More settings", start_season, season_help)),
    ses = , holt = , winters = shiny::tagList(
      if (method == "winters") shiny::tagList(season_length, season_type),
      shiny::radioButtons(ns("parameter_mode"), "Smoothing parameters", c("Enter them" = "manual", "Find the lowest squared error" = "auto")),
      when("parameter_mode", "manual",
        shiny::numericInput(ns("alpha"), "Alpha: level (0 to 1)", 0.2, min = 0, max = 1, step = 0.001),
        if (method != "ses") shiny::numericInput(ns("beta"), "Beta: trend (0 to 1)", 0.1, min = 0, max = 1, step = 0.001),
        if (method == "winters") shiny::numericInput(ns("gamma"), "Gamma: seasonality (0 to 1)", 0.1, min = 0, max = 1, step = 0.001)),
      shiny::radioButtons(ns("init_mode"), "Initial values", c("Fit a regression" = "regression", "Enter them" = "manual")),
      when("init_mode", "manual",
        shiny::numericInput(ns("init_level"), if (method == "ses") "Initial level S0" else "Initial level", NA),
        if (method != "ses") shiny::numericInput(ns("init_slope"), "Initial slope", NA)),
      pp_more("More settings",
        shiny::numericInput(ns("init_count"), "Observations used for the initial values", NA, min = 0, step = 1),
        if (method == "winters") start_season,
        shiny::p(class = "help-block", if (method == "winters")
          "Blank = the first two cycles. The initial level and slope refer to the end of these observations. Season of the first observation is the first row's place in the cycle."
          else paste0("Blank = 3 observations for regression and 0 for entered values. With 0, the values you enter are S0",
            if (method != "ses") " and G0", ", before the first observation, as in the course.")))),
    arima = shiny::tagList(
      shiny::numericInput(ns("p"), "p: number of past values", 1, min = 0, max = 20, step = 1),
      shiny::numericInput(ns("d"), "d: number of differences", 1, min = 0, max = 2, step = 1),
      shiny::numericInput(ns("q"), "q: number of past shocks", 1, min = 0, max = 20, step = 1),
      shiny::p(class = "help-block", "AR(p): d = 0 and q = 0.", shiny::br(), "MA(q): p = 0 and d = 0.", shiny::br(), "ARMA(p, q): d = 0."),
      pp_more("More settings",
        shiny::checkboxInput(ns("include_constant"), "Allow a mean / drift where appropriate", TRUE))),
    auto_arima = shiny::tagList(
      shiny::numericInput(ns("max_p"), "Largest p", 5, min = 0, max = 10, step = 1),
      shiny::numericInput(ns("max_q"), "Largest q", 5, min = 0, max = 10, step = 1),
      shiny::p(class = "help-block", "The app also chooses d. The total AR and MA order is limited to 5."),
      pp_more("More settings",
        shiny::checkboxInput(ns("include_constant"), "Allow a mean / drift where appropriate", TRUE),
        shiny::selectInput(ns("search_mode"), "Search", c("Thorough (slower)" = "thorough", "Stepwise (faster)" = "fast")),
        shiny::checkboxInput(ns("seasonal_search"), "Also try seasonal ARIMA", FALSE),
        shiny::conditionalPanel(sprintf("input['%s']", ns("seasonal_search")), season_length, start_season))))
}

forecasting_method_ui <- function(id, method) {
  ns <- shiny::NS(id)
  box <- method %in% pp_box_ids
  smoothing <- method %in% c("ses", "holt", "winters")
  identify <- if (method == "arima") shiny::div(class = "pp-panel",
    shiny::h4("1. Look at the ACF and PACF"),
    shiny::radioButtons(ns("look_d"), "Series to look at", inline = TRUE,
      c("Original" = "0", "First difference" = "1", "Second difference" = "2")),
    pp_chart_ui(ns, "identify_plot", "270px"),
    shiny::p("Bars outside the dashed limits (\u00b12/\u221an) are significant."), shiny::uiOutput(ns("sample_note")),
    pp_more("How to choose the model", shiny::tags$table(class = "table pp-rules",
      shiny::tags$thead(shiny::tags$tr(lapply(c("Model", "ACF", "PACF"), function(x) shiny::tags$th(scope = "col", x)))),
      shiny::tags$tbody(
        shiny::tags$tr(shiny::tags$th(scope = "row", "AR(p)"), shiny::tags$td("Dies out slowly"), shiny::tags$td("Stops after lag p")),
        shiny::tags$tr(shiny::tags$th(scope = "row", "MA(q)"), shiny::tags$td("Stops after lag q"), shiny::tags$td("Dies out slowly")),
        shiny::tags$tr(shiny::tags$th(scope = "row", "ARMA(p, q)"), shiny::tags$td("Dies out slowly"), shiny::tags$td("Dies out slowly")))),
      shiny::p("If the ACF hardly decays, the series is not stationary. Look at a difference and use ARIMA with that d.")))
  shiny::tagList(identify, shiny::fluidRow(class = "pp-method",
    shiny::column(3, shiny::div(class = "pp-panel pp-settings",
      shiny::h4(switch(method, arima = "2. Choose the model", auto_arima = "1. Set the search limits", "Settings")),
      forecasting_method_controls(ns, method),
      shiny::numericInput(ns("horizon"), "Periods ahead to forecast", 1, min = 1, max = pp_ahead_max, step = 1),
      shiny::uiOutput(ns("horizon_error")),
      pp_help(pp_ahead_help(method), "Changing it does not refit the model.",
        "The largest value is the number of observations, but at least 12 and at most 60. This limit is a practical choice of our group."),
      shiny::actionButton(ns("run"), "Run Forecast", class = "btn-primary btn-block", icon = shiny::icon("play")))),
    shiny::column(9,
      shiny::div(class = "pp-panel",
        if (box) shiny::h4(if (method == "arima") "3. Forecast" else "2. Forecast"),
        shiny::uiOutput(ns("status")),
        shiny::div(class = "pp-answer", shiny::uiOutput(ns("next_forecast")), shiny::uiOutput(ns("send_forecast_ui"))),
        shiny::uiOutput(ns("metrics")),
        pp_chart_ui(ns, "forecast_plot", "330px"),
        shiny::uiOutput(ns("ahead_note"))),
      shiny::tabsetPanel(
        shiny::tabPanel("Forecast table", shiny::textOutput(ns("accuracy_scope")), DT::DTOutput(ns("forecast_table"))),
        if (box) shiny::tabPanel(if (method == "arima") "4. Check the model" else "3. Check the model",
          shiny::h4("Errors over time", pp_extra_mark()),
          shiny::p("The errors should scatter around zero with no pattern. Error = forecast - actual."),
          pp_chart_ui(ns, "error_plot", "240px"),
          shiny::h4("ACF and PACF of the residuals"),
          shiny::p("In a good model, almost no bar crosses the limits."),
          pp_chart_ui(ns, "acf_residuals", "270px"), shiny::textOutput(ns("ljung_box")),
          pp_more("ACF and PACF of the modelled series", pp_chart_ui(ns, "acf_original", "270px"),
                  pp_chart_ui(ns, "acf_transformed", "270px"))),
        shiny::tabPanel(if (box) "Parameter estimates" else "Method details",
          if (box) shiny::tagList(shiny::uiOutput(ns("model_summary")), shiny::tableOutput(ns("estimates")),
            shiny::h4("Model in course notation"), shiny::uiOutput(ns("course_equation")), shiny::tableOutput(ns("course_terms")),
            pp_more("Technical details",
              shiny::p("AICc is the score of the automatic search. It rewards a small error and penalizes extra parameters, and a lower value is better. AIC and BIC are similar scores. Residual variance is the variance of the model errors."),
              shiny::tableOutput(ns("parameters"))))
          else shiny::tableOutput(ns("parameters")),
          shiny::uiOutput(ns("extra_details")),
          if (method == "moving_average") DT::DTOutput(ns("search_table")),
          if (method %in% c("seasonal_factors", "decomposition")) shiny::tableOutput(ns("seasonal_table")),
          if (method %in% c("seasonal_factors", "decomposition")) shiny::plotOutput(ns("component_plot")),
          if (smoothing || method == "decomposition") shiny::plotOutput(ns("regression_plot")))))))
}

forecasting_method_server <- function(id, method, data_bundle, send_forecast = NULL, reset = NULL, send_inventory = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    parameters <- shiny::reactive({
      params <- list(n = input$n, search_max = input$search_max,
        parameter_mode = input$parameter_mode, alpha = input$alpha, beta = input$beta, gamma = input$gamma,
        init_mode = input$init_mode, init_count = input$init_count,
        init_level = input$init_level, init_slope = input$init_slope,
        period = input$period, start_phase = input$start_phase, type = input$season_type,
        p = input$p, d = input$d, q = input$q, include_constant = input$include_constant,
        seasonal_search = input$seasonal_search, max_p = input$max_p, max_q = input$max_q,
        search_mode = input$search_mode)
      if (method == "auto_arima" && !isTRUE(input$seasonal_search)) {
        params$period <- params$start_phase <- 1L
      }
      if (method == "weighted_average" && !identical(input$parameter_mode, "auto")) {
        pieces <- trimws(strsplit(if (is.null(input$weights)) "" else input$weights, ",", fixed = TRUE)[[1]])
        params$weights <- suppressWarnings(as.numeric(pieces))
      }
      params
    })
    current <- shiny::reactive({
      data <- tryCatch(data_bundle(), error = identity)
      if (inherits(data, "error")) return(list(error = conditionMessage(data), from_data = TRUE))
      list(data = data, parameters = parameters())
    })
    if (method %in% c("seasonal_factors", "decomposition", "winters", "auto_arima")) {
      # Each new upload or calendar interval starts from its natural cycle (12 for monthly dates). A manual
      # season length survives later cell edits of the same data; numeric periods and row order keep it too.
      season_source <- shiny::reactive({
        data <- tryCatch(data_bundle(), error = function(e) NULL)
        if (is.null(data) || is.null(data$calendar)) NULL else list(calendar = data$calendar, upload = data$upload, name = data$name)
      })
      season_default <- function() tryCatch(pp_season_length(data_bundle()), error = function(e) NA_real_)
      applied_source <- NULL
      pp_on_reset(reset, function() {
        cycle <- if (is.null(season_source())) NA_real_ else season_default()
        if (!is.na(cycle)) shiny::updateNumericInput(session, "period", value = cycle)
      })
      shiny::observeEvent(season_source(), {
        source <- season_source()
        if (identical(source, applied_source)) return()
        applied_source <<- source
        cycle <- season_default()
        if (!is.na(cycle) && !identical(as.numeric(input$period), cycle)) shiny::updateNumericInput(session, "period", value = cycle)
      })
    }
    outcome <- shiny::reactiveVal(NULL)
    run_model <- function() {
      signature <- current()
      if (!is.null(signature$error)) {
        outcome(list(signature = signature, error = signature$error)); return()
      }
      fit <- tryCatch(shiny::withProgress(message = "Calculating forecast", value = 0.3, {
        result <- pp_fit(method, signature$data$y, signature$parameters)
        shiny::incProgress(0.7)
        result
      }), error = identity)
      if (inherits(fit, "error")) outcome(list(signature = signature, error = conditionMessage(fit)))
      else outcome(list(signature = signature, result = fit, error = NULL))
    }
    shiny::observeEvent(input$run, run_model(), ignoreInit = TRUE)
    # Settings sent by Compare methods: fill the boxes, wait until the page returns them, then run.
    pending <- shiny::reactiveVal(NULL)
    pp_on_reset(reset, function() { outcome(NULL); pending(NULL) })
    apply_settings <- function(settings) {
      for (name in names(settings)) {
        value <- settings[[name]]
        update <- switch(name, parameter_mode = , init_mode = shiny::updateRadioButtons,
          season_type = shiny::updateSelectInput, include_constant = NULL, weights = shiny::updateTextInput, shiny::updateNumericInput)
        if (name == "include_constant") shiny::updateCheckboxInput(session, name, value = value)
        else if (identical(update, shiny::updateRadioButtons) || identical(update, shiny::updateSelectInput)) update(session, name, selected = value)
        else update(session, name, value = value)
      }
      pending(settings)
    }
    shiny::observe({
      settings <- pending()
      shiny::req(settings)
      arrived <- vapply(names(settings), function(name) {
        now <- input[[name]]; value <- settings[[name]]
        if (length(value) == 1L && is.na(value)) length(now) == 0L || is.na(now) else isTRUE(all.equal(now, value))
      }, logical(1))
      shiny::req(all(arrived), is.null(current()$error))
      pending(NULL)
      shiny::isolate(run_model())
    })
    ready <- shiny::reactive({
      state <- outcome()
      if (is.null(state) || !is.null(state$error) || !identical(state$signature, current())) return(NULL)
      state$result
    })
    # Periods ahead is a view of the fitted model, so it is not part of the run signature.
    horizon <- shiny::reactive({
      value <- input$horizon
      if (is.null(value)) return(1L)
      observations <- length(current()$data$y)
      limit <- pp_ahead_limit(observations)
      tryCatch(pp_integer(value, "Periods ahead to forecast", 1L, limit), error = function(e) simpleError(sprintf(
        "Periods ahead to forecast must be a whole number from 1 to %d. You have %d observations.", limit, observations)))
    })
    ahead <- shiny::reactive({
      result <- ready()
      h <- horizon()
      if (is.null(result) || inherits(h, "error")) return(NULL)
      tryCatch({
        table <- pp_interval(result, pp_ahead(result, h))
        periods <- current()$data$future
        if (length(periods) < h) periods <- as.character(length(result$actual) + seq_len(h))
        cbind(data.frame(Period = periods[seq_len(h)], stringsAsFactors = FALSE), table)
      }, error = identity)
    })
    output$status <- shiny::renderUI({
      signature <- current()
      # The data panel above already gives the reason.
      if (isTRUE(signature$from_data)) return(shiny::p(class = "help-block", "The forecast appears here when the data above are ready."))
      if (!is.null(signature$error)) return(shiny::div(class = "alert alert-info", signature$error))
      state <- outcome()
      if (is.null(state)) return(shiny::p("Check the settings and click Run Forecast."))
      if (!identical(state$signature, signature)) return(shiny::div(class = "alert alert-warning", "Data or settings changed. Click Run Forecast to calculate current results."))
      if (!is.null(state$error)) return(shiny::div(class = "alert alert-danger", state$error))
      result <- state$result
      later <- ahead()
      shown <- if (is.data.frame(later)) nrow(later) else 1L
      shiny::tagList(shiny::p(sprintf("Series: %s | Observations: %d | Forecast horizon: %d period%s", signature$data$name,
                                      length(result$actual), shown, if (shown == 1L) "" else "s")),
        if (!is.null(result$details$model_name)) shiny::p(paste("Model:", result$details$model_name)),
        if (length(result$warnings)) shiny::tags$details(shiny::tags$summary("Method notes"),
          shiny::tags$ul(lapply(result$warnings, shiny::tags$li))))
    })
    output$next_forecast <- shiny::renderUI({
      result <- ready(); shiny::req(result)
      number <- function(x) format(x, digits = 7, trim = TRUE)
      next_row <- pp_interval(result, pp_ahead(result, 1L))
      shiny::tagList(
        shiny::div(class = "pp-answer-main", sprintf("Next-period forecast: %s", number(result$forecast))),
        if (is.finite(next_row$Lower_95)) shiny::div(sprintf("95%% prediction interval: %s to %s", number(next_row$Lower_95), number(next_row$Upper_95)),
          pp_extra_mark(), pp_help(if (identical(result$ahead$type, "model"))
            "The interval comes from the fitted Box-Jenkins model."
            else sprintf("Forecast \u00b1 1.96 \u00d7 1.25 \u00d7 MAD, because 1.25 \u00d7 MAD estimates the standard deviation of the errors. MAD = %s.", number(result$metrics$mad)))))
    })
    # The limit depends on the data, so nothing is reported before a series is ready.
    output$horizon_error <- shiny::renderUI({
      h <- horizon()
      if (inherits(h, "error") && is.null(current()$error)) shiny::div(class = "alert alert-danger", role = "alert", conditionMessage(h))
    })
    output$ahead_note <- shiny::renderUI({
      h <- horizon()
      if (inherits(h, "error")) return(NULL)
      later <- ahead()
      if (inherits(later, "error")) return(shiny::div(class = "alert alert-danger", conditionMessage(later)))
      if (!is.data.frame(later) || h == 1L) return(NULL)
      result <- ready()
      origin <- current()$data$labels[length(result$actual)]
      notes <- sprintf("Forecasts for %s to %s are made at %s, the last observation. The forecast %d periods ahead is %s.",
                       later$Period[1], later$Period[h], origin, h, format(later$Forecast[h], digits = 7, trim = TRUE))
      if (all(result$actual >= 0) && any(later$Forecast < 0)) {
        notes <- c(notes, "Some later forecasts are negative because the fitted trend is extended without a lower limit.")
      }
      half <- length(result$actual) %/% 2L
      if (h > half) notes <- c(notes, sprintf(
        "You have %d observations. Forecasts beyond %d periods are less reliable.", length(result$actual), half))
      if (!identical(result$ahead$type, "model")) notes <- c(notes,
        "The interval uses the size of past one-step errors, so later periods are less certain than it shows.")
      shiny::tagList(lapply(notes, shiny::p))
    })
    if (is.function(send_forecast)) {
      transfer <- shiny::reactive({
        result <- ready()
        if (is.null(result)) return(NULL)
        later <- ahead()
        if (!is.data.frame(later)) return(NULL)
        demand <- later$Forecast
        if (!is.numeric(demand) || any(!is.finite(demand)) || any(demand < 0)) {
          return(list(message = "Aggregate Planning accepts finite, non-negative demand forecasts."))
        }
        data <- current()$data
        period <- as.character(later$Period)
        series <- as.character(data$name)
        if (length(series) != 1L || anyNA(c(period, series)) || any(!nzchar(trimws(c(period, series))))) {
          return(list(message = "A next-period label and a series name are required for Aggregate Planning."))
        }
        list(payload = list(period = period, demand = demand, series = series, method = result$method, calendar = data$calendar))
      })
      output$send_forecast_ui <- shiny::renderUI({
        candidate <- transfer()
        if (is.null(candidate)) return(NULL)
        if (!is.null(candidate$message)) return(shiny::p(class = "help-block", candidate$message))
        shiny::tagList(shiny::actionButton(session$ns("send_forecast"),
          if (length(candidate$payload$demand) == 1L) "Send to Aggregate Planning" else sprintf("Send %d periods to Aggregate Planning", length(candidate$payload$demand))),
          if (is.function(send_inventory)) shiny::actionButton(session$ns("send_inventory"), "Send to Inventory Planning"), pp_extra_mark())
      })
      shiny::observeEvent(input$send_forecast, {
        candidate <- transfer()
        if (is.null(candidate$payload)) {
          message <- if (is.null(candidate)) "Run Forecast to send a current result." else candidate$message
          shiny::showNotification(message, type = "warning")
          return()
        }
        send_forecast(candidate$payload)
      }, ignoreInit = TRUE)
      if (is.function(send_inventory)) shiny::observeEvent(input$send_inventory, {
        candidate <- transfer()
        if (!is.null(candidate$payload)) send_inventory(candidate$payload)
      }, ignoreInit = TRUE)
    }
    output$accuracy_scope <- shiny::renderText({
      result <- ready(); shiny::req(result)
      metrics <- result$metrics
      periods <- current()$data$labels
      range <- if (metrics$count) sprintf("%s to %s", periods[min(metrics$periods)], periods[max(metrics$periods)]) else "none"
      scope <- sprintf("%s. Evaluated periods: %s (%d observations).", result$accuracy_label, range, metrics$count)
      # The N search scores every window on the same later periods, while the table below lists every forecast.
      listed <- which(!is.na(result$errors))
      if (length(listed) <= metrics$count) return(scope)
      all_periods <- pp_metrics(result$actual, result$fitted, listed)
      paste(scope, sprintf("Over all %d forecasts in the table below: MAD %s, MSE %s, MAPE %s%%.", length(listed),
        format(all_periods$mad, digits = 7), format(all_periods$mse, digits = 7), format(all_periods$mape, digits = 7)))
    })
    output$metrics <- shiny::renderUI({
      result <- ready(); shiny::req(result)
      value <- function(x) if (is.finite(x)) format(round(x, 4), nsmall = 2, big.mark = ",", trim = TRUE) else "N/A"
      item <- function(name, text) shiny::div(class = "pp-metric", shiny::span(name), shiny::strong(text))
      shiny::div(class = "pp-metrics", item("MAD", value(result$metrics$mad)), item("MSE", value(result$metrics$mse)),
        item("MAPE", if (is.finite(result$metrics$mape)) paste0(value(result$metrics$mape), "%") else "N/A"),
        pp_help(sprintf("Calculated from %d past forecasts. Error = forecast - actual, so a positive error means the forecast was too high.", result$metrics$count),
          "MAD is in the original units. MSE gives more weight to large misses. MAPE is a percentage."))
    })
    forecast_frame <- shiny::reactive({
      result <- ready(); shiny::req(result)
      frame <- data.frame(Period = current()$data$labels, Actual = c(result$actual, NA_real_),
                          Forecast = c(result$fitted, result$forecast), Error = c(result$errors, NA_real_), Lower = NA_real_, Upper = NA_real_)
      later <- ahead()
      if (is.data.frame(later) && nrow(later) > 1L) {
        frame <- rbind(frame, data.frame(Period = later$Period[-1L], Actual = NA_real_,
                                         Forecast = later$Forecast[-1L], Error = NA_real_, Lower = NA_real_, Upper = NA_real_))
      }
      if (is.data.frame(later)) {
        future <- length(result$actual) + seq_len(nrow(later))
        frame$Lower[future] <- later$Lower_95
        frame$Upper[future] <- later$Upper_95
      }
      frame
    })
    output$forecast_table <- DT::renderDT({
      frame <- forecast_frame()
      # Open on the page with the first future forecast.
      first <- length(ready()$actual)
      DT::formatRound(DT::datatable(frame, rownames = FALSE,
        colnames = c("Period", "Actual", "Forecast", "Error", "Lower 95%", "Upper 95%"),
        options = list(pageLength = 10, displayStart = 10L * (first %/% 10L), dom = "tp", scrollX = TRUE, order = list())), c("Actual", "Forecast", "Error", "Lower", "Upper"), 4)
    }, server = FALSE)
    pp_chart_server(input, output, session, "forecast_plot", "Forecast", function(size) {
      frame <- forecast_frame()
      frame$Position <- seq_len(nrow(frame))
      ticks <- unique(as.integer(pretty(frame$Position, n = 8)))
      ticks <- ticks[ticks >= 1 & ticks <= nrow(frame)]
      observed <- length(ready()$actual)
      ggplot2::ggplot(frame, ggplot2::aes(x = Position)) +
        (if (nrow(frame) > observed + 1L) ggplot2::geom_vline(xintercept = observed + 0.5, linetype = "dotted", colour = "grey50")) +
        (if (any(is.finite(frame$Lower))) ggplot2::geom_ribbon(ggplot2::aes(ymin = Lower, ymax = Upper, fill = "95% interval"), alpha = 0.18, na.rm = TRUE)) +
        # A band needs two periods, so a single forecast gets a bar.
        (if (nrow(frame) == observed + 1L && any(is.finite(frame$Lower))) ggplot2::geom_errorbar(ggplot2::aes(ymin = Lower, ymax = Upper), width = 0.15, colour = "#2166AC", na.rm = TRUE)) +
        ggplot2::scale_fill_manual(values = c("95% interval" = "#2166AC")) +
        ggplot2::geom_line(ggplot2::aes(y = Actual, colour = "Actual"), na.rm = TRUE) +
        ggplot2::geom_point(ggplot2::aes(y = Actual, colour = "Actual"), na.rm = TRUE) +
        ggplot2::geom_line(ggplot2::aes(y = Forecast, colour = "Forecast / fitted"), linetype = "dashed", na.rm = TRUE) +
        ggplot2::geom_point(ggplot2::aes(y = Forecast, colour = "Forecast / fitted"), shape = 17, na.rm = TRUE) +
        ggplot2::scale_x_continuous(breaks = ticks, labels = frame$Period[ticks]) +
        ggplot2::scale_colour_manual(values = c(Actual = "#222222", "Forecast / fitted" = "#2166AC")) +
        ggplot2::labs(x = "Period", y = current()$data$name, colour = NULL, fill = NULL) +
        ggplot2::theme_minimal(base_size = size) +
        ggplot2::theme(legend.position = "top", axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
    }, function(x, panel) {
      frame <- forecast_frame()
      i <- min(max(1L, round(x)), nrow(frame))
      row <- frame[i, , drop = FALSE]
      lines <- c(Period = as.character(row$Period), Actual = if (is.finite(row$Actual)) pp_tip_number(row$Actual),
        Forecast = if (is.finite(row$Forecast)) pp_tip_number(row$Forecast), Error = if (is.finite(row$Error)) pp_tip_number(row$Error),
        "95% interval" = if (is.finite(row$Lower)) paste(pp_tip_number(row$Lower), "to", pp_tip_number(row$Upper)))
      list(x = i, lines = lines)
    })
    setting_text <- function(values) data.frame(Setting = gsub("_", " ", names(values)),
      Value = vapply(values, function(value) paste(format(value, digits = 7, trim = TRUE), collapse = ", "), character(1)))
    output$model_summary <- shiny::renderUI({
      result <- ready(); shiny::req(result, result$details$model)
      order <- result$parameters
      shiny::tagList(shiny::p(shiny::strong(paste("Model:", result$details$model_name))),
        shiny::p(sprintf("p = %d past value%s, d = %d difference%s, q = %d past shock%s.", order$p, if (order$p == 1) "" else "s",
          order$d, if (order$d == 1) "" else "s", order$q, if (order$q == 1) "" else "s")),
        if (!is.null(pp_arima_level_note(result))) shiny::p(pp_arima_level_note(result)))
    })
    output$parameters <- shiny::renderTable({
      result <- ready(); shiny::req(result)
      setting_text(result$parameters)
    }, rownames = FALSE)
    output$extra_details <- shiny::renderUI({
      result <- ready(); shiny::req(result)
      shiny::tagList(
        if (!is.null(result$details$search)) shiny::h4("Candidate windows on common evaluation periods"),
        if (!is.null(result$details$seasonal)) shiny::h4("Seasonal components"),
        if (!is.null(result$details$initialization)) {
          initial <- result$details$initialization
          shiny::tagList(shiny::p(if (initial$count == 0L) sprintf("Manual initial %s at period 0, before the first observation; every observation is forecast and evaluated.",
              if (is.null(result$parameters$Initial_slope)) "level S0 applies" else "states S0 and G0 apply") else
              sprintf("Initialization uses rows 1 to %d. States refer to period %d; subsequent forecasts use later observations only.", initial$count, initial$count)),
            if (length(initial$seasonal)) shiny::p(paste("Initial seasonal components (in observation order):", paste(signif(initial$seasonal, 6), collapse = ", "))))
        })
    })
    output$search_table <- DT::renderDT({
      result <- ready(); shiny::req(result, result$details$search)
      search <- result$details$search
      periods <- current()$data$labels
      table <- data.frame(N = search$N, MSE = search$MSE, `First evaluated period` = periods[search$Evaluation_start],
        `Last evaluated period` = periods[search$Evaluation_end],
        Selected = ifelse(search$N == result$parameters$N, "Lowest MSE", ""), check.names = FALSE)
      DT::formatRound(DT::datatable(table, rownames = FALSE, selection = "none",
        options = list(pageLength = 10, dom = if (nrow(table) > 10L) "tip" else "t", order = list())), "MSE", 4)
    }, server = FALSE)
    output$seasonal_table <- shiny::renderTable({
      result <- ready(); shiny::req(result, result$details$seasonal)
      table <- result$details$seasonal
      # An additive component is an amount in the series' units, not a multiplier.
      if (identical(result$parameters$Seasonality, "additive")) names(table)[names(table) == "Factor"] <- "Amount added"
      table
    }, digits = 6)
    output$component_plot <- shiny::renderPlot({
      result <- ready(); shiny::req(result)
      components <- result$details$decomposition
      shiny::req(!is.null(components))
      columns <- setdiff(names(components), "Position")
      long <- do.call(rbind, lapply(columns, function(name) data.frame(Position = components$Position, Component = name, Value = components[[name]])))
      long$Component <- factor(long$Component, levels = intersect(c("Actual", "Trend", "Seasonal", "Adjusted", "Remainder"), columns))
      ggplot2::ggplot(long, ggplot2::aes(Position, Value)) + ggplot2::geom_line(na.rm = TRUE) +
        ggplot2::facet_wrap(~Component, scales = "free_y", ncol = 2) + ggplot2::theme_minimal(base_size = 15) +
        ggplot2::labs(x = "Period", y = NULL)
    })
    output$regression_plot <- shiny::renderPlot({
      result <- ready(); shiny::req(result)
      initial <- result$details$initialization
      regression <- if (!is.null(initial)) initial$regression else result$details$regression
      shiny::req(!is.null(regression))
      observed <- if (!is.null(initial)) initial$initialization_data else result$details$decomposition$Adjusted
      old <- graphics::par(mfrow = c(1, 2)); on.exit(graphics::par(old))
      # The limits cover the line as well as the points, and few periods get whole-number ticks.
      graphics::plot(seq_along(observed), observed, xlab = "Period", ylab = "Adjusted / initialization series", main = "Regression fit",
        ylim = range(observed, regression$fitted, finite = TRUE), xaxt = "n")
      ticks <- pretty(seq_along(observed))
      graphics::axis(1, at = ticks[ticks == round(ticks)])
      graphics::lines(seq_along(observed), regression$fitted, col = "steelblue", lwd = 2)
      graphics::plot(regression$fitted, regression$residuals, xlab = "Fitted", ylab = "Residual", main = "Residuals versus fitted")
      graphics::abline(h = 0, lty = 2)
    })
    if (method == "arima") {
      pp_correlation_chart(input, output, session, "identify_plot", "ACF and PACF", function() {
        data <- current()$data
        shiny::validate(shiny::need(!is.null(data), "Choose a data source first."))
        d <- as.integer(input$look_d)
        shiny::validate(shiny::need(length(data$y) > d + 3L, "More observations are needed."))
        list(values = if (d) diff(data$y, differences = d) else data$y,
             title = c("Original series", "First difference", "Second difference")[d + 1L])
      })
      output$sample_note <- shiny::renderUI({
        n <- length(current()$data$y)
        if (n > 0L && n < 72L) shiny::p(class = "help-block", sprintf(
          "This series has %d observations. Box and Jenkins recommend at least 72, so read the ACF and the model with care.", n))
      })
    }
    if (method %in% pp_box_ids) {
      pp_correlation_chart(input, output, session, "acf_original", "Original series", function() {
        result <- ready(); if (!is.null(result)) list(values = result$actual, title = "Original series") })
      pp_correlation_chart(input, output, session, "acf_transformed", "Modelled series", function() {
        result <- ready(); if (!is.null(result)) list(values = result$details$transformed, title = "Series after differencing") })
      pp_correlation_chart(input, output, session, "acf_residuals", "Model residuals", function() {
        result <- ready(); if (!is.null(result)) list(values = result$details$residuals, title = "Model residuals") })
      error_frame <- shiny::reactive({
        frame <- forecast_frame()
        frame$Position <- seq_len(nrow(frame))
        frame[is.finite(frame$Error), , drop = FALSE]
      })
      pp_chart_server(input, output, session, "error_plot", "Errors over time", function(size) {
        frame <- error_frame()
        ticks <- unique(as.integer(pretty(frame$Position, n = 8)))
        ticks <- ticks[ticks >= min(frame$Position) & ticks <= max(frame$Position)]
        ggplot2::ggplot(frame, ggplot2::aes(Position, Error)) + ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
          ggplot2::geom_line(colour = "#2166AC") + ggplot2::geom_point(colour = "#2166AC") +
          ggplot2::scale_x_continuous(breaks = ticks, labels = forecast_frame()$Period[ticks]) +
          ggplot2::labs(x = "Period", y = "Error") + ggplot2::theme_minimal(base_size = size)
      }, function(x, panel) {
        frame <- error_frame()
        row <- frame[which.min(abs(frame$Position - x)), , drop = FALSE]
        list(x = row$Position, lines = c(Period = as.character(row$Period), Error = pp_tip_number(row$Error)))
      })
    }
    output$estimates <- shiny::renderTable({
      result <- ready(); shiny::req(result, result$details$estimates)
      table <- result$details$estimates
      names(table)[names(table) == "Standard_error"] <- "Standard error"
      table
    }, digits = 6, na = "not available")
    output$course_equation <- shiny::renderUI({
      result <- ready(); shiny::req(result, result$details$course)
      course <- result$details$course
      shiny::tagList(shiny::p(shiny::code(course$equation)),
        shiny::p(class = "help-block", "R reports moving-average terms with a plus sign and the series mean;",
          "the course writes -b e(t-1) and the constant c. The table converts the estimates above.",
          if (nzchar(course$note)) course$note))
    })
    output$course_terms <- shiny::renderTable({
      result <- ready(); shiny::req(result, result$details$course)
      table <- result$details$course$table
      names(table) <- c("Term", "Value", "From R estimate")
      table
    }, digits = 6)
    output$ljung_box <- shiny::renderText({
      result <- ready(); shiny::req(result)
      p <- result$details$ljung_box_p
      if (is.null(p) || !is.finite(p)) "Ljung-Box check: insufficient residual degrees of freedom or variation."
      else sprintf("Ljung-Box residual check: lag %d, p-value %.5f. This is a diagnostic, not a guarantee of model validity.", result$details$ljung_box_lag, p)
    })
    list(result = ready, current = current, outcome = outcome, ahead = ahead, apply = apply_settings)
  })
}

# Observations per seasonal cycle implied by a calendar interval; NA when the interval implies none.
pp_calendar_cycle <- function(unit) {
  cycles <- c(hour = 24, day = 7, week = 52, month = 12, quarter = 4)
  if (length(unit) == 1L && unit %in% names(cycles)) cycles[[unit]] else NA_real_
}

# Season length suggested by the series when its periods have no calendar: the clear peak of the
# autocorrelation after a straight trend is removed. NA when there is no such peak.
pp_guess_season <- function(y) {
  n <- length(y)
  if (!is.numeric(y) || n < 8L || any(!is.finite(y))) return(NA_real_)
  detrended <- stats::residuals(stats::lm(y ~ seq_len(n)))
  if (stats::sd(detrended) <= 1e-9 * max(1, abs(mean(y)))) return(NA_real_)
  longest <- min(24L, n %/% 2L)
  r <- as.numeric(stats::acf(detrended, lag.max = min(longest + 1L, n - 1L), plot = FALSE)$acf)[-1L]
  lags <- 2:min(longest, length(r) - 1L)
  peak <- lags[r[lags] > r[lags - 1L] & r[lags] > r[lags + 1L] & r[lags] > max(0.3, 2 / sqrt(n))]
  # A season of 4 also peaks at 8 and 12, so the shortest of the clear peaks is taken.
  if (length(peak)) as.numeric(min(peak[r[peak] >= 0.8 * max(r[peak])])) else NA_real_
}

# A calendar gives the season without looking at the values. Otherwise the values suggest it; the last `hidden` values
# are left out, because Compare methods may not learn anything from the periods it hides.
pp_season_length <- function(data, hidden = 0L) {
  cycle <- pp_calendar_cycle(data$calendar)
  if (is.na(cycle) && identical(data$calendar, "period")) pp_guess_season(utils::head(data$y, max(0L, length(data$y) - hidden))) else cycle
}

forecasting_ui <- function(id, data_ui = NULL) {
  ns <- shiny::NS(id)
  methods <- pp_catalog()
  groups <- unique(methods$group)
  choices <- stats::setNames(lapply(groups, function(group) {
    rows <- methods[methods$group == group, , drop = FALSE]
    as.list(stats::setNames(rows$id, rows$label))
  }), groups)
  forecast <- shiny::tagList(
    shiny::div(class = "pp-panel pp-method-bar",
      shiny::selectInput(ns("method"), "Forecasting method", choices, selectize = FALSE, width = "360px"),
      shiny::uiOutput(ns("method_hint"), class = "pp-method-hint")),
    do.call(shiny::tabsetPanel, c(list(id = ns("method_page"), type = "hidden"), lapply(methods$id, function(method)
      shiny::tabPanelBody(method, forecasting_method_ui(ns(paste0("method_", method)), method))))))
  shiny::tagList(
    shiny::h3("Forecasting"),
    if (!is.null(data_ui)) shiny::div(class = "pp-panel pp-source-bar",
      shiny::selectInput(ns("library_file"), "Data source", c("Enter rows manually" = ""), selectize = FALSE),
      pp_more("Add another file", shiny::fileInput(ns("file"), NULL, accept = c(".xlsx", ".csv"))),
      shiny::div(class = "pp-source-end", shiny::actionButton(ns("example"), "Load example data", class = "btn-sm")),
      data_ui),
    shiny::tabsetPanel(id = ns("step"),
      shiny::tabPanel("Forecast", value = "forecast", forecast),
      shiny::tabPanel(shiny::tagList("Compare methods", pp_extra_mark()), value = "compare", forecast_compare_ui(ns("compare")))))
}

# Example for a first look: six years of quarterly demand with a trend and a season (made-up numbers).
pp_example_demand <- function() {
  demand <- round((200 + 4 * 1:24) * c(0.85, 1.05, 1.25, 0.85) + c(3, -5, 2, 6, -4, 1, 5, -2, -6, 4, 0, 3, 2, -1, -4, 5, 1, 6, -3, -2, 4, 0, -5, 2))
  data.frame(Period = 1:24, Demand = demand)
}

forecasting_server <- function(id, data_bundle, send_forecast = NULL, library = NULL, reset = NULL, send_inventory = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    if (!is.null(library)) pp_source_server(input, session, library, "forecasting", empty = "Enter rows manually")
    if (!is.null(library)) shiny::observeEvent(input$example, {
      known <- Filter(function(file) file$name == "example_demand.csv", library$files())
      if (length(known)) return(library$activate("forecasting", known[[1L]]$id))
      path <- tempfile(fileext = ".csv")
      utils::write.csv(pp_example_demand(), path, row.names = FALSE)
      library$add(list(name = "example_demand.csv", datapath = path), "forecasting")
      unlink(path)
    })
    shiny::observeEvent(input$method, shiny::updateTabsetPanel(session, "method_page", selected = input$method))
    output$method_hint <- shiny::renderUI(pp_forecast_hint(shiny::req(input$method)))
    methods <- pp_catalog()
    modules <- lapply(methods$id, function(method) {
      forecasting_method_server(paste0("method_", method), method, data_bundle, send_forecast = send_forecast, reset = reset, send_inventory = send_inventory)
    })
    names(modules) <- methods$id
    forecast_compare_server("compare", data_bundle, reset = reset, open_method = function(method, settings) {
      shiny::updateSelectInput(session, "method", selected = method)
      shiny::updateTabsetPanel(session, "step", selected = "forecast")
      modules[[method]]$apply(settings)
    })
    modules
  })
}
