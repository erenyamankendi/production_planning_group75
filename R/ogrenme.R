# Unit learning curve: the time for unit u is Y(u) = a u^(-b) with b = -ln(L) / ln(2), so the time
# per unit falls to L times its previous value each time cumulative output doubles.
learning_curve <- function(first_time, rate, unit = 10, units = 50) {
  positive <- function(x) length(x) == 1L && is.numeric(x) && is.finite(x) && x > 0
  if (!positive(first_time)) pp_stop("Time for the first unit must be a number greater than 0.")
  if (!positive(rate) || rate > 1) pp_stop("Learning rate must be a number greater than 0 and at most 1.")
  a <- as.numeric(first_time)
  rate <- as.numeric(rate)
  unit <- pp_integer(unit, "Unit to evaluate", 1L, 1e6)
  units <- pp_integer(units, "Units to plot", 2L, 1e4)
  b <- -log(rate) / log(2)
  time <- function(u) a * u^(-b)
  cumulative <- sum(time(seq_len(unit)))
  doubling <- as.integer(2^(0:floor(log2(max(units, unit)))))
  list(first_time = a, rate = rate, b = b, unit = unit, unit_time = time(unit),
       cumulative = cumulative, average = cumulative / unit,
       curve = data.frame(unit = seq_len(units), time = time(seq_len(units))),
       doubling = data.frame(Unit = doubling, Time_per_unit = time(doubling),
                             Ratio_to_previous = c(NA, time(doubling[-1L]) / time(doubling[-length(doubling)])),
                             Cumulative_time = cumsum(time(seq_len(max(doubling))))[doubling]))
}

learning_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(shiny::h3("Learning Curve"),
    shiny::fluidRow(class = "pp-method",
      shiny::column(3, shiny::div(class = "pp-panel pp-settings", shiny::h4("Settings"),
        shiny::numericInput(ns("first_time"), "Time for the first unit (a)", 100, min = 0),
        shiny::sliderInput(ns("rate"), "Learning rate (L)", 0.6, 0.99, 0.8, step = 0.01),
        shiny::numericInput(ns("unit"), "Unit to evaluate (u)", 10, min = 1, step = 1),
        shiny::numericInput(ns("units"), "Units to plot", 50, min = 2, step = 1),
        pp_help("At an 80% learning rate, the time per unit falls to 80% of its previous value each time the total output doubles.",
          "Enter the first time in any unit, such as labour hours. The results use the same unit."))),
      shiny::column(9, shiny::div(class = "pp-panel", shiny::uiOutput(ns("summary")), pp_chart_ui(ns, "curve", "340px")),
        shiny::div(class = "pp-panel", shiny::h4("Each doubling of cumulative output"), shiny::tableOutput(ns("doubling"))))))
}

learning_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    result <- shiny::reactive({
      shiny::req(input$rate)
      tryCatch(learning_curve(input$first_time, input$rate, input$unit, input$units), error = identity)
    })
    output$summary <- shiny::renderUI({
      curve <- result()
      if (inherits(curve, "error")) return(shiny::div(class = "alert alert-warning", conditionMessage(curve)))
      number <- function(x) format(signif(x, 6), big.mark = ",", scientific = FALSE, trim = TRUE)
      shiny::tagList(
        shiny::div(class = "pp-answer-main", sprintf("Unit %d takes %s", curve$unit, number(curve$unit_time))),
        shiny::p(sprintf("Y(u) = a u^(-b), with b = -ln(%s) / ln(2) = %s.", number(curve$rate), number(curve$b))),
        shiny::p(shiny::strong(sprintf("Y(%d) = %s x %d^(-%s) = %s.", curve$unit,
          number(curve$first_time), curve$unit, number(curve$b), number(curve$unit_time)))),
        shiny::p(sprintf("Units 1 to %d take %s in total, an average of %s per unit.", curve$unit,
          number(curve$cumulative), number(curve$average))))
    })
    pp_chart_server(input, output, session, "curve", "Unit learning curve", function(size) {
      curve <- result()
      shiny::req(!inherits(curve, "error"))
      plot <- ggplot2::ggplot(curve$curve, ggplot2::aes(unit, time)) + ggplot2::geom_line(colour = "#2166AC", linewidth = 1) +
        ggplot2::labs(x = "Cumulative units", y = "Time per unit") + ggplot2::expand_limits(y = 0) + ggplot2::theme_minimal(base_size = size)
      if (curve$unit <= nrow(curve$curve)) plot <- plot +
        ggplot2::annotate("point", x = curve$unit, y = curve$unit_time, colour = "#B35806", size = 3.5) +
        ggplot2::annotate("text", x = curve$unit, y = curve$unit_time, label = sprintf("Y(%d) = %s", curve$unit, signif(curve$unit_time, 5)),
          colour = "#B35806", hjust = -0.15, vjust = -0.6, size = size / 2.8)
      plot
    }, function(x, panel) {
      curve <- result()$curve
      i <- min(max(1L, round(x)), nrow(curve))
      list(x = i, lines = c(Unit = as.character(i), "Time per unit" = pp_tip_number(curve$time[i])))
    })
    output$doubling <- shiny::renderTable({
      curve <- result()
      shiny::req(!inherits(curve, "error"))
      table <- curve$doubling
      names(table) <- c("Unit", "Time per unit", "Ratio to previous doubling", "Cumulative time")
      table
    }, digits = 4, na = "")
  })
}
