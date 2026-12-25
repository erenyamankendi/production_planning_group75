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
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::numericInput(ns("first_time"), "Time for the first unit (a)", 100, min = 0),
      shiny::sliderInput(ns("rate"), "Learning rate (L)", 0.6, 0.99, 0.8, step = 0.01),
      shiny::numericInput(ns("unit"), "Unit to evaluate (u)", 10, min = 1, step = 1),
      shiny::numericInput(ns("units"), "Units to plot", 50, min = 2, step = 1),
      shiny::p(class = "help-block", "Enter the first-unit time in any unit, such as labor hours; results use the same unit.")),
    shiny::mainPanel(shiny::h3("Learning Curve"),
      pp_presentation_hint("Read the curve", "At an 80% learning rate, the time per unit falls to 80% of its previous value each time cumulative output doubles."),
      shiny::uiOutput(ns("summary")),
      shiny::plotOutput(ns("curve")),
      shiny::h4("Each doubling of cumulative output"),
      shiny::tableOutput(ns("doubling")))
  )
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
        shiny::p(sprintf("Y(u) = a u^(-b), with b = -ln(%s) / ln(2) = %s.", number(curve$rate), number(curve$b))),
        shiny::p(shiny::strong(sprintf("Unit %d takes Y(%d) = %s x %d^(-%s) = %s.", curve$unit, curve$unit,
          number(curve$first_time), curve$unit, number(curve$b), number(curve$unit_time)))),
        shiny::p(sprintf("Units 1 to %d take %s in total, an average of %s per unit.", curve$unit,
          number(curve$cumulative), number(curve$average))))
    })
    output$curve <- shiny::renderPlot({
      curve <- result()
      shiny::req(!inherits(curve, "error"))
      graphics::plot(curve$curve$unit, curve$curve$time, type = "l", lwd = 2,
                     xlab = "Cumulative units", ylab = "Time per unit", main = "Unit learning curve")
      if (curve$unit <= nrow(curve$curve)) {
        graphics::points(curve$unit, curve$unit_time, pch = 19, col = "firebrick")
        graphics::text(curve$unit, curve$unit_time, sprintf("Y(%d) = %s", curve$unit, signif(curve$unit_time, 5)),
                       pos = 4, col = "firebrick")
      }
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
