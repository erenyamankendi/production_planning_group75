# Added by Group 75: hide the last periods, forecast them with each method and rank the methods by MAD.
pp_compare_methods <- function(y, holdout = 4L, period = 1L, start_phase = 1L, type = "multiplicative") {
  y <- pp_series(y)
  holdout <- pp_holdout(holdout, length(y))
  period <- pp_integer(period, "Season length", 1L)
  start_phase <- pp_integer(start_phase, "Season of the first observation", 1L, period)
  history <- utils::head(y, -holdout)
  actual <- utils::tail(y, holdout)
  catalog <- pp_catalog()
  ids <- c("moving_average", "weighted_average", "ses", "seasonal_factors", "holt", "decomposition", "winters", "auto_arima")
  seasonal <- c("seasonal_factors", "decomposition", "winters")
  number <- function(x) format(round(x, 3), trim = TRUE)
  describe <- function(id, result) {
    p <- result$parameters
    switch(id,
      moving_average = paste("N =", p$N),
      weighted_average = paste("N = 3, weights", p$Weights_most_recent_first),
      ses = paste("alpha =", number(p$alpha)),
      holt = sprintf("alpha = %s, beta = %s", number(p$alpha), number(p$beta)),
      winters = sprintf("alpha = %s, beta = %s, gamma = %s", number(p$alpha), number(p$beta), number(p$gamma)),
      auto_arima = sprintf("ARIMA(%d, %d, %d)", p$p, p$d, p$q),
      sprintf("season length %d", period))
  }
  runs <- lapply(ids, function(id) tryCatch({
    if (id %in% seasonal && period < 2L) pp_stop("Enter a season length above 1.")
    found <- pp_fit(id, history, list(parameter_mode = "auto", n = 3L, period = if (id == "auto_arima") 1L else period,
      start_phase = if (id == "auto_arima") 1L else start_phase, type = type, search_mode = "fast"))
    # Rounded settings that can be typed on the method's own screen; the comparison uses exactly these.
    settings <- pp_compare_settings(id, found, period, start_phase, type)
    result <- pp_fit(if (id == "auto_arima") "arima" else id, history, pp_compare_params(id, settings))
    forecast <- pp_ahead(result, holdout)$Forecast
    scores <- pp_metrics(actual, forecast)
    list(settings = paste0(describe(id, result), if (isTRUE(found$details$thorough_instead)) ", found by the thorough search"), forecast = forecast, scores = scores, inputs = settings)
  }, error = function(e) list(error = conditionMessage(e))))
  names(runs) <- ids
  ok <- vapply(runs, function(run) is.null(run$error), logical(1))
  if (!any(ok)) pp_stop("No method could forecast the hidden periods. Use a longer series or hide fewer periods.")
  pick <- function(field) vapply(runs[ok], function(run) run$scores[[field]], numeric(1))
  label <- function(id) ifelse(id == "auto_arima", "Auto ARIMA (no season)", catalog$label[match(id, catalog$id)])
  table <- data.frame(id = ids[ok], Method = label(ids[ok]), Settings = vapply(runs[ok], function(run) run$settings, character(1)),
    MAD = pick("mad"), MSE = pick("mse"), MAPE = pick("mape"), stringsAsFactors = FALSE, row.names = NULL)
  table <- table[order(table$MAD), , drop = FALSE]
  rownames(table) <- NULL
  list(table = table, actual = actual, history = history, holdout = holdout,
    forecasts = lapply(runs[table$id], function(run) run$forecast), inputs = lapply(runs[table$id], function(run) run$inputs),
    skipped = data.frame(Method = label(ids[!ok]), Reason = vapply(runs[!ok], function(run) run$error, character(1)),
                         stringsAsFactors = FALSE, row.names = NULL))
}

# Values for the boxes of the method screen. Smoothing parameters and weights keep three decimals.
pp_compare_settings <- function(id, result, period, start_phase, type) {
  p <- result$parameters
  smoothing <- c(alpha = "alpha", beta = "beta", gamma = "gamma")
  season <- list(period = as.integer(period), start_phase = as.integer(start_phase))
  switch(id,
    moving_average = list(parameter_mode = "manual", n = as.integer(p$N)),
    weighted_average = list(parameter_mode = "manual", n = as.integer(p$N), weights = pp_weight_text(result$details$weights, 3L)),
    ses = , holt = , winters = c(list(parameter_mode = "manual", init_mode = "regression", init_count = NA_real_),
      lapply(p[intersect(smoothing, names(p))], function(x) round(as.numeric(x), 3)),
      if (id == "winters") c(season, list(season_type = type))),
    seasonal_factors = season,
    decomposition = c(season, list(season_type = type)),
    auto_arima = list(p = as.integer(p$p), d = as.integer(p$d), q = as.integer(p$q),
      include_constant = any(c("intercept", "drift") %in% names(stats::coef(result$details$model)))))
}

pp_compare_params <- function(id, settings) {
  settings$type <- settings$season_type
  if (!is.null(settings$weights)) settings$weights <- as.numeric(strsplit(settings$weights, ",", fixed = TRUE)[[1L]])
  settings
}

# The comparison used the visible periods only. On its own screen the method searches again with all periods.
# Box-Jenkins keeps the chosen order, and its coefficients are estimated from all periods.
pp_compare_open <- function(id, settings) {
  if (!id %in% c("moving_average", "weighted_average", "ses", "holt", "winters")) return(settings)
  settings <- settings[setdiff(names(settings), c("weights", "alpha", "beta", "gamma", if (id == "moving_average") "n"))]
  settings$parameter_mode <- "auto"
  if (id == "moving_average") settings$search_max <- NA_real_
  settings
}

forecast_compare_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(class = "pp-method",
    shiny::column(3, shiny::div(class = "pp-panel pp-settings", shiny::h4("Settings"),
      shiny::numericInput(ns("holdout"), "Last periods to hide", 4, min = 1, step = 1),
      shiny::numericInput(ns("period"), "Season length (1 = no season)", 1, min = 1, step = 1),
      shiny::p(class = "help-block", "Suggested from the calendar, or else from the periods that stay visible. Check it against what you know."),
      pp_more("More settings",
        shiny::numericInput(ns("start_phase"), "Season of the first observation", 1, min = 1, step = 1),
        shiny::selectInput(ns("type"), "Seasonality", c("Multiplicative" = "multiplicative", "Additive (added by Group 75)" = "additive"))),
      shiny::actionButton(ns("run"), "Compare", class = "btn-primary btn-block"))),
    shiny::column(9, shiny::div(class = "pp-panel",
      shiny::div(class = "pp-lead", "Which method suits this series? The app hides the last periods, forecasts them from the earlier data and checks which method came closest.",
        pp_help("Each method finds its own best parameters from the earlier data only, rounded to three decimals. All forecasts are made at once from the last visible period.",
          "The ranking uses MAD. It describes these hidden periods and does not guarantee the future.")),
      shiny::uiOutput(ns("answer")),
      pp_chart_ui(ns, "plot", "300px"),
      DT::DTOutput(ns("table")),
      shiny::uiOutput(ns("skipped")))))
}

forecast_compare_server <- function(id, data_bundle, open_method = NULL, reset = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    # The season length is suggested from the calendar or from the visible periods, never from the hidden ones. The
    # suggestion follows the data and the number of hidden periods until the user types a season. A new file, a new
    # series or Reset starts again from a suggestion.
    applied <- NULL
    resets <- 0L
    typed <- FALSE      # the user changed the season
    arrived <- FALSE    # the page has sent its first value
    sent <- numeric()   # suggestions that the page has not returned yet
    shiny::observeEvent(input$period, {
      place <- match(suppressWarnings(as.numeric(input$period)), sent)
      if (!is.na(place)) { sent <<- sent[-seq_len(place)]; typed <<- FALSE }
      else if (arrived) typed <<- TRUE
      arrived <<- TRUE
    }, priority = 10)
    shiny::observeEvent(tryCatch(list(if (is.function(reset)) reset(), data_bundle(), input$holdout), error = function(e) NULL), {
      data <- data_bundle()
      observations <- length(data$y)
      limit <- pp_holdout_limit(observations)
      shiny::updateNumericInput(session, "holdout", max = limit)
      count <- if (is.function(reset)) reset() else 0L
      source <- list(data$calendar, data$upload, data$name, count)
      new_source <- !identical(source, applied)
      if (!new_source && typed) return()
      # With an invalid number of hidden periods the largest valid one is left out.
      hidden <- tryCatch(pp_holdout(input$holdout, observations), error = function(e) limit)
      cycle <- pp_season_length(data, hidden)
      if (is.na(cycle)) cycle <- 1
      shown <- if (length(sent)) utils::tail(sent, 1L) else suppressWarnings(as.numeric(input$period))
      same <- identical(as.numeric(shown), as.numeric(cycle))
      # Reset puts the first value back into the box, so the same suggestion is sent once more.
      again <- !identical(count, resets)
      if (new_source) { applied <<- source; resets <<- count; typed <<- FALSE }
      if (same && !again) return()
      sent <<- c(sent, cycle)
      shiny::updateNumericInput(session, "period", value = cycle)
    })
    request <- shiny::reactive(list(data = data_bundle(), holdout = input$holdout, period = input$period,
                                    start_phase = input$start_phase, type = input$type))
    outcome <- shiny::reactiveVal(NULL)
    pp_on_reset(reset, function() outcome(NULL))
    shiny::observeEvent(input$run, {
      selected <- tryCatch(request(), error = identity)
      value <- if (inherits(selected, "error")) selected else tryCatch(shiny::withProgress(message = "Comparing methods", value = 0.4,
        pp_compare_methods(selected$data$y, selected$holdout, selected$period, selected$start_phase, selected$type)), error = identity)
      outcome(list(request = selected, value = value))
    })
    state <- shiny::reactive({
      saved <- outcome()
      if (is.null(saved)) return(NULL)
      now <- tryCatch(request(), error = identity)
      # A result never stays next to a number of hidden periods that cannot be used.
      problem <- if (!inherits(now, "error")) tryCatch({ pp_holdout(now$holdout, length(now$data$y)); NULL }, error = identity)
      if (!is.null(problem)) return(problem)
      unusable <- inherits(saved$value, "error") && inherits(now, "error")
      if (!unusable && !identical(saved$request, now)) return(simpleError("Data or settings changed. Click Compare again."))
      saved$value
    })
    ready <- shiny::reactive({ value <- state(); shiny::req(value, !inherits(value, "error")); value })
    output$answer <- shiny::renderUI({
      value <- state()
      if (is.null(value)) return(NULL)
      if (inherits(value, "error")) return(shiny::div(class = "alert alert-warning", conditionMessage(value)))
      tied <- value$table$Method[value$table$MAD <= value$table$MAD[1] * (1 + 1e-9) + 1e-12]
      winner <- if (length(tied) == 1L) paste(tied, "had") else
        paste(paste(utils::head(tied, -1L), collapse = ", "), "and", utils::tail(tied, 1L), "tied for")
      shiny::div(class = "pp-answer", shiny::div(class = "pp-answer-main", sprintf("%s the lowest MAD (%s) on the last %d period%s.",
          winner, format(round(value$table$MAD[1], 2), nsmall = 2), value$holdout, if (value$holdout == 1L) "" else "s")),
        if (outcome()$request$period == 1) shiny::div(class = "alert alert-warning",
          "The seasonal methods were left out because the season length is 1. If the series has a season, enter its length and compare again."),
        if (is.function(open_method)) shiny::div(shiny::actionButton(session$ns("open"), "Use this method"),
          pp_help("Opens the method and finds its settings again from all periods, including the hidden ones. The settings in the table below belong to this test.")))
    })
    shiny::observeEvent(input$open, {
      id <- ready()$table$id[1]
      open_method(if (id == "auto_arima") "arima" else id, pp_compare_open(id, ready()$inputs[[id]]))
    })
    output$table <- DT::renderDT({
      table <- ready()$table[c("Method", "Settings", "MAD", "MSE", "MAPE")]
      names(table)[5] <- "MAPE (%)"
      DT::formatRound(DT::datatable(table, selection = "none", options = list(dom = "t", ordering = FALSE, paging = FALSE, scrollX = TRUE)),
                      c("MAD", "MSE", "MAPE (%)"), 2)
    }, server = FALSE)
    pp_chart_server(input, output, session, "plot", "Hidden periods", function(size) {
      value <- ready()
      labels <- outcome()$request$data$labels
      n <- length(value$history); all <- c(value$history, value$actual)
      best <- utils::head(value$table, 3L)
      lines <- do.call(rbind, lapply(seq_len(nrow(best)), function(i) data.frame(Position = n + seq_len(value$holdout),
        Value = value$forecasts[[best$id[i]]], Series = best$Method[i])))
      lines$Series <- factor(lines$Series, levels = best$Method)
      from <- max(1L, n - 3L * value$holdout + 1L, n - 23L)
      shown <- data.frame(Position = seq.int(from, length(all)), Value = all[seq.int(from, length(all))])
      ticks <- unique(as.integer(pretty(shown$Position, n = 8))); ticks <- ticks[ticks >= from & ticks <= length(all)]
      ggplot2::ggplot(shown, ggplot2::aes(Position, Value)) +
        ggplot2::geom_vline(xintercept = n + 0.5, linetype = "dotted", colour = "grey50") +
        ggplot2::geom_line(colour = "#222222") + ggplot2::geom_point(colour = "#222222") +
        ggplot2::geom_line(data = lines, ggplot2::aes(colour = Series, linetype = Series), linewidth = 1) +
        ggplot2::geom_point(data = lines, ggplot2::aes(colour = Series, shape = Series), size = 2.4) +
        ggplot2::scale_colour_manual(values = stats::setNames(c("#2166AC", "#B35806", "#5AAE61")[seq_len(nrow(best))], best$Method)) +
        ggplot2::scale_x_continuous(breaks = ticks, labels = labels[ticks]) +
        ggplot2::labs(x = "Period", y = outcome()$request$data$name, colour = NULL, linetype = NULL, shape = NULL,
                      subtitle = "Black: actual values.\nRight of the dotted line: hidden periods, three closest methods.") +
        ggplot2::guides(colour = ggplot2::guide_legend(ncol = 2), linetype = ggplot2::guide_legend(ncol = 2), shape = ggplot2::guide_legend(ncol = 2)) +
        ggplot2::theme_minimal(base_size = size) + ggplot2::theme(legend.position = "top")
    }, function(x, panel) {
      value <- ready()
      n <- length(value$history); all <- c(value$history, value$actual)
      i <- min(max(1L, round(x)), length(all))
      best <- utils::head(value$table, 3L)
      lines <- c(Period = as.character(outcome()$request$data$labels[i]), Actual = pp_tip_number(all[i]))
      if (i > n) for (k in seq_len(nrow(best))) lines[[best$Method[k]]] <- pp_tip_number(value$forecasts[[best$id[k]]][i - n])
      list(x = i, lines = lines)
    })
    output$skipped <- shiny::renderUI({
      skipped <- ready()$skipped
      if (nrow(skipped)) pp_more(sprintf("%d method%s not compared", nrow(skipped), if (nrow(skipped) == 1L) "" else "s"),
        shiny::tags$ul(lapply(seq_len(nrow(skipped)), function(i) shiny::tags$li(shiny::strong(skipped$Method[i]), ": ", skipped$Reason[i]))))
    })
    ready
  })
}
