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
    "The fitted model gives the multi-step forecasts; their 95% prediction intervals are under Box-Jenkins diagnostics.")
  paste("Forecasts F(t, t+\u03c4) are made at the last observation t and use no later data.", rule)
}

forecasting_method_ui <- function(id, method) {
  ns <- shiny::NS(id)
  catalog <- pp_catalog()
  label <- catalog$label[match(method, catalog$id)]
  smoothing <- method %in% c("ses", "holt", "winters")
  box <- method %in% c("ar", "ma", "arma", "arima", "auto_arima")
  seasonal <- method %in% c("seasonal_factors", "decomposition", "winters", "auto_arima")
  controls <- shiny::tagList()
  if (method %in% c("moving_average", "weighted_average")) {
    if (method == "moving_average") controls <- shiny::tagAppendChildren(controls,
      shiny::radioButtons(ns("parameter_mode"), "Window selection", c("Manual" = "manual", "Minimum MSE" = "auto")),
      shiny::conditionalPanel(sprintf("input['%s'] == 'manual'", ns("parameter_mode")),
        shiny::numericInput(ns("n"), "N: past periods", 3, min = 1, step = 1)),
      shiny::conditionalPanel(sprintf("input['%s'] == 'auto'", ns("parameter_mode")),
        shiny::numericInput(ns("search_max"), "Search upper limit (blank = half of observations)", NA, min = 1, step = 1),
        shiny::p(class = "help-block", "All candidate windows are scored on the same periods. Equal MSE selects the smaller N.")))
    else controls <- shiny::tagAppendChildren(controls,
      shiny::numericInput(ns("n"), "N: past periods", 3, min = 1, step = 1),
      shiny::radioButtons(ns("parameter_mode"), "Weights", c("Manual" = "manual", "Minimum MSE" = "auto")),
      shiny::conditionalPanel(sprintf("input['%s'] == 'manual'", ns("parameter_mode")),
        shiny::textInput(ns("weights"), "Weights, most recent period first", "0.5, 0.3, 0.2"),
        shiny::p(class = "help-block", "Enter N non-negative weights separated by commas. Their sum must be 1.")),
      shiny::conditionalPanel(sprintf("input['%s'] == 'auto'", ns("parameter_mode")),
        shiny::p(class = "help-block", sprintf(paste("Finds the non-negative weights summing to 1 with the lowest one-step MSE over periods N+1 to the end (N up to %d).",
          "A longer window can only lower this fitted MSE, so N stays your choice."), pp_wma_search_max))))
  }
  if (seasonal) controls <- shiny::tagAppendChildren(controls,
    shiny::numericInput(ns("period"), "Season length", if (method == "auto_arima") 1 else 4,
                        min = if (method == "auto_arima") 1 else 2, step = 1),
    shiny::numericInput(ns("start_phase"), "Season of the first observation", 1, min = 1, step = 1),
    shiny::p(class = "help-block", paste("Examples: 4 quarters per cycle, 12 months per cycle. With a date period column the season length starts from the",
      "calendar interval in Data Management (24 hourly, 7 daily, 52 weekly, 12 monthly, 4 quarterly); change it if your cycle differs.",
      "Starting season identifies the first row's place in that cycle.")))
  if (method %in% c("decomposition", "winters")) controls <- shiny::tagAppendChildren(controls,
    shiny::selectInput(ns("season_type"), "Seasonality", c("Additive" = "additive", "Multiplicative (positive data)" = "multiplicative")))
  if (smoothing) {
    controls <- shiny::tagAppendChildren(controls,
      shiny::radioButtons(ns("parameter_mode"), "Smoothing parameters", c("Manual" = "manual", "Optimize squared errors" = "auto")),
      shiny::conditionalPanel(sprintf("input['%s'] == 'manual'", ns("parameter_mode")),
        shiny::sliderInput(ns("alpha"), "Alpha: level", 0, 1, 0.2, step = 0.01),
        if (method != "ses") shiny::sliderInput(ns("beta"), "Beta: trend", 0, 1, 0.1, step = 0.01),
        if (method == "winters") shiny::sliderInput(ns("gamma"), "Gamma: seasonality", 0, 1, 0.1, step = 0.01)),
      shiny::hr(),
      shiny::radioButtons(ns("init_mode"), "Initialization", c("Regression" = "regression", "Manual" = "manual")),
      shiny::numericInput(ns("init_count"), "Initialization observations (blank = default)", NA, min = 0, step = 1),
      shiny::p(class = "help-block", if (method == "winters")
        "Default: first two cycles. Seasonal components are estimated from this prefix; regression uses its seasonally adjusted data."
        else paste("Default: first 3 observations for regression, or 0 for manual initialization. Initial states refer to the end of this prefix.",
          "With 0, the values you enter are S0", if (method != "ses") "and G0", "before the first observation, as in the course; every observation is then forecast.")),
      shiny::conditionalPanel(sprintf("input['%s'] == 'manual'", ns("init_mode")),
        shiny::numericInput(ns("init_level"), "Level at the end of initialization", NA),
        if (method != "ses") shiny::numericInput(ns("init_slope"), "Slope per period at the end of initialization", NA)))
  }
  if (box) {
    if (method == "auto_arima") controls <- shiny::tagAppendChildren(controls,
      shiny::numericInput(ns("max_p"), "Maximum p", 5, min = 0, max = 10, step = 1),
      shiny::numericInput(ns("max_q"), "Maximum q", 5, min = 0, max = 10, step = 1),
      shiny::checkboxInput(ns("seasonal_search"), "Consider seasonal ARIMA (season length > 1)", FALSE),
      shiny::selectInput(ns("search_mode"), "AICc search", c("Thorough (slower)" = "thorough", "Stepwise (faster)" = "fast")),
      shiny::p(class = "help-block", "Total AR/MA order is limited to 5. Differencing is selected separately. Approximate likelihood search is disabled."))
    else controls <- shiny::tagAppendChildren(controls,
      if (method != "ma") shiny::numericInput(ns("p"), "p: autoregressive order", 1,
                                                min = if (method == "arima") 0 else 1, max = 20, step = 1),
      if (method == "arima") shiny::numericInput(ns("d"), "d: differencing order", 1, min = 0, max = 2, step = 1),
      if (method != "ar") shiny::numericInput(ns("q"), "q: moving-average error order", 1,
                                                min = if (method == "arima") 0 else 1, max = 20, step = 1))
    controls <- shiny::tagAppendChildren(controls,
      shiny::checkboxInput(ns("include_constant"), "Allow a mean / drift where appropriate", TRUE),
      if (method == "ma") shiny::p(class = "help-block", "This MA model uses past shocks. It is different from the Moving Average forecasting method."))
  }
  shiny::sidebarLayout(
    shiny::sidebarPanel(shiny::h4("Model settings"), shiny::p("Data are supplied by Data Management."),
      controls, shiny::hr(), shiny::actionButton(ns("run"), "Run Forecast", class = "btn-primary", icon = shiny::icon("play"))),
    shiny::mainPanel(shiny::h3(label), pp_forecast_hint(method), shiny::uiOutput(ns("status")),
      shiny::h4(shiny::textOutput(ns("next_forecast"))),
      shiny::uiOutput(ns("send_forecast_ui")),
      shiny::tabsetPanel(
        shiny::tabPanel("Forecast",
          shiny::numericInput(ns("horizon"), "Periods ahead to forecast", 1, min = 1, max = pp_ahead_max, step = 1, width = "220px"),
          shiny::p(class = "help-block", pp_ahead_help(method), "Changing it does not refit the model."),
          shiny::uiOutput(ns("ahead_note")),
          shiny::plotOutput(ns("forecast_plot"), height = "340px"),
          shiny::h4("MAD, MSE and MAPE"),
          pp_presentation_hint("Read the errors", "Error = actual - forecast. MAD is in the original units. MSE gives more weight to large misses. MAPE expresses the error as a percentage."),
          shiny::textOutput(ns("accuracy_scope")),
          shiny::tableOutput(ns("metrics")), shiny::h4("Forecasts by period"), DT::DTOutput(ns("forecast_table"))),
        shiny::tabPanel("Method details", shiny::tableOutput(ns("parameters")),
          shiny::uiOutput(ns("extra_details")),
          if (method == "moving_average") DT::DTOutput(ns("search_table")),
          if (method %in% c("seasonal_factors", "decomposition")) shiny::tableOutput(ns("seasonal_table")),
          if (method %in% c("seasonal_factors", "decomposition")) shiny::plotOutput(ns("component_plot")),
          if (smoothing || method == "decomposition") shiny::plotOutput(ns("regression_plot"))),
        if (box) shiny::tabPanel("Box-Jenkins diagnostics",
          pp_presentation_hint("Check the residuals", "ACF and PACF show how values are related across lags. Look for a pattern that the fitted model has left behind."),
          shiny::h4("Parameter estimates"), shiny::tableOutput(ns("estimates")),
          shiny::h4("Model in course notation"), shiny::uiOutput(ns("course_equation")), shiny::tableOutput(ns("course_terms")),
          shiny::h4("Next-period prediction intervals"), shiny::tableOutput(ns("intervals")),
          shiny::conditionalPanel(sprintf("input['%s'] > 1", ns("horizon")),
            shiny::h4("95% prediction intervals by periods ahead"), shiny::tableOutput(ns("ahead_intervals"))),
          shiny::plotOutput(ns("acf_original")), shiny::plotOutput(ns("acf_transformed")),
          shiny::plotOutput(ns("acf_residuals")), shiny::textOutput(ns("ljung_box")))
      )))
}

forecasting_method_server <- function(id, method, data_bundle, send_forecast = NULL) {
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
      if (method == "weighted_average" && !identical(input$parameter_mode, "auto")) {
        pieces <- trimws(strsplit(if (is.null(input$weights)) "" else input$weights, ",", fixed = TRUE)[[1]])
        params$weights <- suppressWarnings(as.numeric(pieces))
      }
      params
    })
    current <- shiny::reactive({
      data <- tryCatch(data_bundle(), error = identity)
      if (inherits(data, "error")) return(list(error = conditionMessage(data)))
      list(data = data, parameters = parameters())
    })
    if (method %in% c("seasonal_factors", "decomposition", "winters", "auto_arima")) {
      # Each new upload or calendar interval starts from its natural cycle (12 for monthly dates). A manual
      # season length survives later cell edits of the same data; numeric periods and row order keep it too.
      season_source <- shiny::reactive({
        data <- tryCatch(data_bundle(), error = function(e) NULL)
        if (is.null(data) || is.null(data$calendar)) NULL else list(calendar = data$calendar, upload = data$upload)
      })
      applied_source <- NULL
      shiny::observeEvent(season_source(), {
        source <- season_source()
        if (identical(source, applied_source)) return()
        applied_source <<- source
        cycle <- pp_calendar_cycle(source$calendar)
        if (!is.na(cycle) && !identical(as.numeric(input$period), cycle)) shiny::updateNumericInput(session, "period", value = cycle)
      })
    }
    outcome <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$run, {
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
    }, ignoreInit = TRUE)
    ready <- shiny::reactive({
      state <- outcome()
      if (is.null(state) || !is.null(state$error) || !identical(state$signature, current())) return(NULL)
      state$result
    })
    # Periods ahead is a view of the fitted model, so it is not part of the run signature.
    horizon <- shiny::reactive({
      value <- input$horizon
      if (is.null(value)) return(1L)
      tryCatch(pp_integer(value, "Periods ahead to forecast", 1L, pp_ahead_max), error = identity)
    })
    ahead <- shiny::reactive({
      result <- ready()
      h <- horizon()
      if (is.null(result) || inherits(h, "error")) return(NULL)
      tryCatch({
        table <- pp_ahead(result, h)
        periods <- current()$data$future
        if (length(periods) < h) periods <- as.character(length(result$actual) + seq_len(h))
        cbind(data.frame(Period = periods[seq_len(h)], stringsAsFactors = FALSE), table)
      }, error = identity)
    })
    output$status <- shiny::renderUI({
      signature <- current()
      if (!is.null(signature$error)) return(shiny::div(class = "alert alert-info", signature$error))
      state <- outcome()
      if (is.null(state)) return(shiny::p("Select the model settings and click Run Forecast."))
      if (!identical(state$signature, signature)) return(shiny::div(class = "alert alert-warning", "Data or settings changed. Click Run Forecast to calculate current results."))
      if (!is.null(state$error)) return(shiny::div(class = "alert alert-danger", state$error))
      result <- state$result
      later <- ahead()
      shown <- if (is.data.frame(later)) nrow(later) else 1L
      shiny::tagList(shiny::p(sprintf("Series: %s | Observations: %d | Forecast horizon: %d period%s", signature$data$name,
                                      length(result$actual), shown, if (shown == 1L) "" else "s")),
        if (length(result$warnings)) shiny::tags$details(shiny::tags$summary("Method notes"),
          shiny::tags$ul(lapply(result$warnings, shiny::tags$li))))
    })
    output$next_forecast <- shiny::renderText({
      result <- ready(); shiny::req(result)
      sprintf("Next-period forecast: %s", format(result$forecast, digits = 7, trim = TRUE))
    })
    output$ahead_note <- shiny::renderUI({
      h <- horizon()
      if (inherits(h, "error")) return(shiny::div(class = "alert alert-danger", conditionMessage(h)))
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
      shiny::tagList(lapply(notes, shiny::p))
    })
    if (is.function(send_forecast)) {
      catalog <- pp_catalog()
      label <- catalog$label[match(method, catalog$id)]
      transfer <- shiny::reactive({
        result <- ready()
        if (is.null(result)) return(NULL)
        demand <- result$forecast
        if (!is.numeric(demand) || length(demand) != 1L || !is.finite(demand) || demand < 0) {
          return(list(message = "Aggregate Planning accepts finite, non-negative demand forecasts."))
        }
        data <- current()$data
        period <- tail(as.character(data$labels), 1L)
        series <- as.character(data$name)
        if (length(data$labels) != length(result$actual) + 1L || length(series) != 1L ||
            anyNA(c(period, series)) || any(!nzchar(trimws(c(period, series))))) {
          return(list(message = "A next-period label and a series name are required for Aggregate Planning."))
        }
        list(payload = list(period = period, demand = demand, series = series, method = label))
      })
      output$send_forecast_ui <- shiny::renderUI({
        candidate <- transfer()
        if (is.null(candidate)) return(NULL)
        if (!is.null(candidate$message)) return(shiny::p(class = "help-block", candidate$message))
        shiny::actionButton(session$ns("send_forecast"), "Send to Aggregate Planning")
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
    output$metrics <- shiny::renderTable({
      result <- ready(); shiny::req(result)
      data.frame(Measure = c("MAD", "MSE", "MAPE (%)"),
                 Value = c(result$metrics$mad, result$metrics$mse, result$metrics$mape),
                 Observations = result$metrics$count)
    }, digits = 4, na = "N/A")
    forecast_frame <- shiny::reactive({
      result <- ready(); shiny::req(result)
      frame <- data.frame(Period = current()$data$labels, Actual = c(result$actual, NA_real_),
                          Forecast = c(result$fitted, result$forecast), Error = c(result$errors, NA_real_))
      later <- ahead()
      if (is.data.frame(later) && nrow(later) > 1L) {
        frame <- rbind(frame, data.frame(Period = later$Period[-1L], Actual = NA_real_,
                                         Forecast = later$Forecast[-1L], Error = NA_real_))
      }
      frame
    })
    output$forecast_table <- DT::renderDT({
      frame <- forecast_frame()
      DT::formatRound(DT::datatable(frame, rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE, order = list())), c("Actual", "Forecast", "Error"), 4)
    }, server = FALSE)
    output$forecast_plot <- shiny::renderPlot({
      frame <- forecast_frame()
      frame$Position <- seq_len(nrow(frame))
      ticks <- unique(as.integer(pretty(frame$Position, n = 8)))
      ticks <- ticks[ticks >= 1 & ticks <= nrow(frame)]
      observed <- length(ready()$actual)
      ggplot2::ggplot(frame, ggplot2::aes(x = Position)) +
        (if (nrow(frame) > observed + 1L) ggplot2::geom_vline(xintercept = observed + 0.5, linetype = "dotted", colour = "grey50")) +
        ggplot2::geom_line(ggplot2::aes(y = Actual, colour = "Actual"), na.rm = TRUE) +
        ggplot2::geom_point(ggplot2::aes(y = Actual, colour = "Actual"), na.rm = TRUE) +
        ggplot2::geom_line(ggplot2::aes(y = Forecast, colour = "Forecast / fitted"), linetype = "dashed", na.rm = TRUE) +
        ggplot2::geom_point(ggplot2::aes(y = Forecast, colour = "Forecast / fitted"), shape = 17, na.rm = TRUE) +
        ggplot2::scale_x_continuous(breaks = ticks, labels = frame$Period[ticks]) +
        ggplot2::scale_colour_manual(values = c(Actual = "#222222", "Forecast / fitted" = "#2166AC")) +
        ggplot2::labs(x = "Period", y = current()$data$name, colour = NULL) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(legend.position = "top", axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
    })
    output$parameters <- shiny::renderTable({
      result <- ready(); shiny::req(result)
      data.frame(Setting = gsub("_", " ", names(result$parameters)),
        Value = vapply(result$parameters, function(value) paste(format(value, digits = 7, trim = TRUE), collapse = ", "), character(1)))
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
        ggplot2::facet_wrap(~Component, scales = "free_y", ncol = 2) + ggplot2::theme_minimal() +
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
    correlation_plot <- function(values, title) {
      values <- values[is.finite(values)]
      if (length(values) < 3L || stats::sd(values) < 1e-12) {
        graphics::plot.new(); graphics::text(0.5, 0.5, paste(title, "- insufficient variation or observations")); return()
      }
      lag <- min(20L, length(values) - 1L)
      old <- graphics::par(mfrow = c(1, 2)); on.exit(graphics::par(old))
      stats::acf(values, lag.max = lag, main = paste(title, "ACF"))
      stats::pacf(values, lag.max = lag, main = paste(title, "PACF"))
    }
    output$acf_original <- shiny::renderPlot({ result <- ready(); shiny::req(result); correlation_plot(result$actual, "Original series") })
    output$acf_transformed <- shiny::renderPlot({
      result <- ready(); shiny::req(result, result$details$transformed)
      correlation_plot(result$details$transformed, "Modelled / differenced series")
    })
    output$acf_residuals <- shiny::renderPlot({
      result <- ready(); shiny::req(result, result$details$residuals)
      correlation_plot(result$details$residuals, "Model residuals")
    })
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
    output$intervals <- shiny::renderTable({ result <- ready(); shiny::req(result); result$details$intervals }, digits = 4)
    output$ahead_intervals <- shiny::renderTable({
      later <- ahead()
      shiny::req(is.data.frame(later), nrow(later) > 1L, "Lower_95" %in% names(later))
      data.frame(`Periods ahead` = later$Ahead, Period = later$Period, Forecast = later$Forecast,
                 `Lower 95%` = later$Lower_95, `Upper 95%` = later$Upper_95, check.names = FALSE)
    }, digits = 4)
    output$ljung_box <- shiny::renderText({
      result <- ready(); shiny::req(result)
      p <- result$details$ljung_box_p
      if (is.null(p) || !is.finite(p)) "Ljung-Box check: insufficient residual degrees of freedom or variation."
      else sprintf("Ljung-Box residual check: lag %d, p-value %.5f. This is a diagnostic, not a guarantee of model validity.", result$details$ljung_box_lag, p)
    })
    list(result = ready, current = current, outcome = outcome, ahead = ahead)
  })
}

# Observations per seasonal cycle implied by a calendar interval; NA when the interval implies none.
pp_calendar_cycle <- function(unit) {
  cycles <- c(hour = 24, day = 7, week = 52, month = 12, quarter = 4)
  if (length(unit) == 1L && unit %in% names(cycles)) cycles[[unit]] else NA_real_
}

forecasting_ui <- function(id) {
  ns <- shiny::NS(id)
  catalog <- pp_catalog()
  groups <- lapply(unique(catalog$group), function(group) {
    rows <- catalog[catalog$group == group, , drop = FALSE]
    methods <- lapply(seq_len(nrow(rows)), function(i) shiny::tabPanel(rows$label[i],
      forecasting_method_ui(ns(paste0("method_", rows$id[i])), rows$id[i])))
    shiny::tabPanel(group, do.call(shiny::tabsetPanel,
      c(list(id = ns(paste0("group_", match(group, unique(catalog$group))))), methods)))
  })
  do.call(shiny::tabsetPanel, c(list(id = ns("group")), groups))
}

forecasting_server <- function(id, data_bundle, send_forecast = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    catalog <- pp_catalog()
    modules <- lapply(catalog$id, function(method) {
      forecasting_method_server(paste0("method_", method), method, data_bundle, send_forecast = send_forecast)
    })
    stats::setNames(modules, catalog$id)
  })
}
