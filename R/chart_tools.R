# Charts that show the values of the nearest period under the pointer and open in a large window.
pp_chart_plot <- function(ns, id, height) shiny::div(class = "pp-chart-area",
  shiny::plotOutput(ns(id), height = height,
    hover = shiny::hoverOpts(ns(paste0(id, "_hover")), delay = 60, delayType = "throttle", nullOutside = TRUE)),
  shiny::uiOutput(ns(paste0(id, "_tip"))))

pp_chart_ui <- function(ns, id, height = "330px") {
  shiny::div(class = "pp-chart", pp_chart_plot(ns, id, height),
    shiny::div(class = "pp-chart-foot", shiny::span("Point at the chart to read the values."), pp_extra_mark(),
      shiny::actionButton(ns(paste0(id, "_expand")), "Enlarge", icon = shiny::icon("expand"), class = "btn-sm")))
}

# draw(size) returns the ggplot. describe(x, panel) returns list(x = the snapped x value, lines = c(name = text)).
# With a third argument y it can find the nearest point of a map, and guide = FALSE hides the vertical line.
pp_chart_server <- function(input, output, session, id, title, draw, describe) {
  tip <- function(name) shiny::renderUI({
    hover <- input[[paste0(name, "_hover")]]
    if (is.null(hover) || is.null(hover$x)) return(NULL)
    info <- tryCatch(if (length(formals(describe)) > 2L) describe(hover$x, hover$panelvar1, hover$y) else describe(hover$x, hover$panelvar1), error = function(e) NULL)
    if (is.null(info) || !length(info$lines)) return(NULL)
    # Position of the nearest period in browser pixels.
    share <- (info$x - hover$domain$left) / (hover$domain$right - hover$domain$left)
    ratio <- if (is.null(hover$img_css_ratio$x)) 1 else hover$img_css_ratio$x
    left <- (hover$range$left + share * (hover$range$right - hover$range$left)) / ratio
    side <- if (share > 0.6) "transform: translateX(-100%); margin-left: -12px;" else "margin-left: 12px;"
    shiny::tagList(if (!isFALSE(info$guide)) shiny::div(class = "pp-tip-line", style = sprintf("left: %.0fpx;", left)),
      shiny::div(class = "pp-tip", style = sprintf("left: %.0fpx; top: %.0fpx; %s", left, max(0, hover$coords_css$y - 20), side),
        lapply(seq_along(info$lines), function(i) shiny::div(shiny::span(names(info$lines)[i]), shiny::strong(info$lines[[i]])))))
  })
  large <- paste0(id, "_large")
  output[[id]] <- shiny::renderPlot(draw(12))
  output[[paste0(id, "_tip")]] <- tip(id)
  output[[large]] <- shiny::renderPlot(draw(16))
  output[[paste0(large, "_tip")]] <- tip(large)
  shiny::observeEvent(input[[paste0(id, "_expand")]], shiny::showModal(shiny::tagAppendAttributes(
    shiny::modalDialog(title = title, pp_chart_plot(session$ns, large, "70vh"), easyClose = TRUE, size = "l",
                       footer = shiny::modalButton("Close")), class = "pp-chart-modal")))
}

pp_tip_number <- function(x) format(round(x, 2), nsmall = 2, big.mark = ",", trim = TRUE)

# ACF and PACF side by side with the course limits, plus and minus 2 / sqrt(n).
pp_correlations <- function(values) {
  values <- values[is.finite(values)]
  if (length(values) < 3L || stats::sd(values) < 1e-12) return(NULL)
  lag <- min(20L, length(values) - 1L)
  acf <- as.numeric(stats::acf(values, lag.max = lag, plot = FALSE)$acf)[-1L]
  pacf <- as.numeric(stats::pacf(values, lag.max = lag, plot = FALSE)$acf)
  data.frame(Lag = c(seq_along(acf), seq_along(pacf)), Value = c(acf, pacf),
    Panel = factor(rep(c("ACF", "PACF"), c(length(acf), length(pacf))), levels = c("ACF", "PACF")), Limit = 2 / sqrt(length(values)))
}

pp_correlation_chart <- function(input, output, session, id, title, series) {
  # series() returns list(values, title) or NULL.
  data <- shiny::reactive({ item <- series(); shiny::req(item); list(table = pp_correlations(item$values), title = item$title) })
  pp_chart_server(input, output, session, id, title, function(size) {
    item <- data()
    shiny::validate(shiny::need(!is.null(item$table), "The ACF needs more observations or some variation in the series."))
    table <- item$table
    table$Significant <- ifelse(abs(table$Value) > table$Limit, "Outside the limits", "Inside the limits")
    ggplot2::ggplot(table, ggplot2::aes(Lag, Value)) + ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
      ggplot2::geom_hline(yintercept = c(-1, 1) * table$Limit[1], linetype = "dashed", colour = "#B35806") +
      ggplot2::geom_segment(ggplot2::aes(xend = Lag, yend = 0, colour = Significant), linewidth = 1.4) +
      ggplot2::scale_colour_manual(values = c("Outside the limits" = "#24384b", "Inside the limits" = "#9db4c4")) +
      ggplot2::facet_wrap(~Panel, ncol = 2) + ggplot2::scale_x_continuous(breaks = function(range) {
        ticks <- pretty(range, 8); ticks[ticks >= 1 & ticks == round(ticks)] }) +
      ggplot2::labs(x = "Lag", y = NULL, colour = NULL, title = item$title) + ggplot2::theme_minimal(base_size = size) +
      ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank())
  }, function(x, panel) {
    table <- data()$table
    table <- table[table$Panel == panel, , drop = FALSE]
    row <- table[which.min(abs(table$Lag - x)), , drop = FALSE]
    list(x = row$Lag, lines = c(Lag = as.character(row$Lag), stats::setNames(format(round(row$Value, 3), nsmall = 3), panel),
      Limits = paste("\u00b1", format(round(row$Limit, 3), nsmall = 3))))
  })
}
