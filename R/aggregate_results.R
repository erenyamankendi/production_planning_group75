ap_results_ui <- function(ns) {
  shiny::tagList(
    shiny::tags$style(shiny::HTML("
      .pp-plan-chart-header, .pp-plan-chart-tools {
        display: flex; align-items: center; flex-wrap: wrap; gap: 8px 16px;
      }
      .pp-plan-chart-header { justify-content: space-between; }
      .pp-plan-chart-header h4, .pp-plan-chart-tools .form-group,
      .pp-plan-chart-tools .checkbox { margin: 0; }
      .pp-plan-chart-tools .shiny-input-container { width: auto; }
      .pp-plan-chart-header { margin: 16px 0 10px; }
      .pp-plan-chart-modal .modal-dialog { width: calc(100% - 24px); margin: 12px auto; }
      .pp-plan-chart-modal .modal-header, .pp-plan-chart-modal .modal-footer {
        padding: 8px 16px;
      }
      .pp-plan-chart-modal .modal-body { padding: 6px 16px; }
      .pp-plan-chart-canvas { height: 76vh; height: max(320px, calc(100vh - 145px)); }
      .pp-plan-chart-modal .pp-plan-chart-note { margin-bottom: 0; }
    ")),
    shiny::h4("Plan results"), shiny::uiOutput(ns("review_status")),
    shiny::uiOutput(ns("plan_results")))
}

ap_chart_note <- function(difference) {
  if (difference) {
    return("Difference = cumulative supply (including subcontracting) minus cumulative net demand. The horizontal line marks zero.")
  }
  "Net demand subtracts starting inventory and adds the ending inventory target to the last period."
}

# Screen text for one numeric column: up to 7 significant digits and no padded zeros, so a rank reads 1
# (not 1.000000) and 30 workers read 30 (not 30.00000). Solver residue far below the column's scale
# (for example 5.7e-14 next to stocks in the hundreds) is shown as 0.
ap_format_number <- function(x) {
  out <- rep("", length(x))
  finite <- is.finite(x)
  if (!any(finite)) return(out)
  scale <- max(abs(x[finite]))
  out[finite] <- vapply(x[finite], function(value) {
    if (abs(value) <= 1e-9 * scale) return("0")
    value <- signif(value, 7)
    scientific <- abs(value) < 1e-4 || abs(value) >= 1e15
    format(value, digits = 7, big.mark = if (scientific) "" else ",", scientific = scientific, trim = TRUE, drop0trailing = TRUE)
  }, character(1))
  out
}

ap_results_datatable <- function(data, cost = FALSE) {
  names(data) <- make.unique(names(data))
  paging <- nrow(data) > 12L
  numbers <- which(vapply(data, is.numeric, logical(1)))
  if (!cost) for (j in numbers) data[[j]] <- ap_format_number(data[[j]])
  table <- DT::datatable(data, rownames = FALSE, selection = "none", class = "compact stripe",
    options = list(dom = if (paging) "tip" else "t", paging = paging, pageLength = 12L,
                   scrollX = TRUE, ordering = FALSE,
                   columnDefs = list(list(className = "dt-right", targets = unname(numbers) - 1L))))
  if (cost) {
    table <- DT::formatRound(table, numbers, digits = 2, dec.mark = ".")
    return(DT::formatStyle(table, "Cost item", target = "row", fontWeight = DT::styleEqual("Total cost", "bold")))
  }
  table
}

ap_results_plot <- function(plans, unit, difference = FALSE, expanded = FALSE) {
  series <- c("In-house production", "Net demand", "Total supply including subcontracting")
  periods <- plans[[1L]]$rows$period
  short_labels <- all(nchar(periods, type = "width") <= 12L)
  tick_count <- if (short_labels) 6L else 5L
  if (expanded) tick_count <- tick_count + 4L
  positions <- unique(round(seq(1, length(periods), length.out = min(tick_count, length(periods)))))
  label_width <- if (expanded) 22L else 14L
  labels <- vapply(periods[positions], function(label) {
    lines <- strwrap(label, width = label_width + 1L)
    lines <- unlist(lapply(lines, function(line) {
      starts <- seq.int(1L, nchar(line), by = label_width)
      substring(line, starts, starts + label_width - 1L)
    }), use.names = FALSE)
    if (length(lines) > 4L) lines <- c(head(lines, 2L), "...", tail(lines, 1L))
    paste(lines, collapse = "\n")
  }, character(1), USE.NAMES = FALSE)
  format_axis <- function(values) {
    magnitude <- abs(values[is.finite(values) & values != 0])
    scientific <- length(magnitude) > 0L && (min(magnitude) < 0.001 || max(magnitude) >= 1e7)
    labels <- format(values, digits = 7, trim = TRUE, scientific = scientific, big.mark = ",")
    labels[!is.na(values) & values == 0] <- "0"
    labels
  }
  data <- do.call(rbind, lapply(names(plans), function(name) {
    rows <- plans[[name]]$rows
    position <- seq_len(nrow(rows))
    if (difference) {
      return(data.frame(position = position, quantity = rows$cumulative_supply - rows$cumulative_net_demand,
                        plan = name))
    }
    values <- list(cumsum(rows$production), rows$cumulative_net_demand)
    if (any(rows$subcontract > 0)) values[[3L]] <- rows$cumulative_supply
    data.frame(position = position, quantity = unlist(values, use.names = FALSE),
      series = rep(series[seq_along(values)], each = nrow(rows)), plan = name)
  }))
  data$plan <- factor(data$plan, levels = names(plans))
  if (!difference) data$series <- factor(data$series, levels = series)
  plot <- ggplot2::ggplot(data, ggplot2::aes(position, quantity))
  show_gap_labels <- difference && length(periods) <= 6L
  if (difference) {
    extent <- max(abs(data$quantity))
    plot <- plot + ggplot2::geom_hline(yintercept = 0, linewidth = 0.6, linetype = "dashed", color = "#657684")
    if (length(periods) > 1L) plot <- plot + ggplot2::geom_line(linewidth = 1, color = "#236681")
    plot <- plot + ggplot2::geom_point(size = 2.6, color = "#236681") +
      ggplot2::coord_cartesian(ylim = if (extent == 0) c(-1, 1) else c(-extent, extent)) +
      ggplot2::labs(y = sprintf("Supply minus net demand (%s)", unit),
        subtitle = if (extent == 0) "Supply equals net demand in every period shown.")
    if (show_gap_labels) {
      data$gap_label <- vapply(data$quantity, format_axis, character(1))
      plot <- plot + ggplot2::geom_text(data = data, ggplot2::aes(label = gap_label),
        vjust = -0.8, size = if (expanded) 4 else 3.5, check_overlap = TRUE, color = "#264052")
    }
  } else {
    plot <- plot + ggplot2::aes(color = series, linetype = series, shape = series)
    if (length(periods) > 1L) plot <- plot + ggplot2::geom_line(ggplot2::aes(linewidth = series))
    plot <- plot + ggplot2::geom_point(ggplot2::aes(size = series), stroke = 1) +
      ggplot2::scale_color_manual(values = stats::setNames(c("#236681", "#A33D2B", "#42672D"), series)) +
      ggplot2::scale_linetype_manual(values = stats::setNames(c("solid", "longdash", "dotted"), series)) +
      ggplot2::scale_shape_manual(values = stats::setNames(c(1, 2, 18), series)) +
      ggplot2::scale_linewidth_manual(values = stats::setNames(c(1.6, 0.85, 0.7), series), guide = "none") +
      ggplot2::scale_size_manual(values = stats::setNames(c(4.8, 3.5, 2.1), series), guide = "none") +
      ggplot2::expand_limits(y = 0) +
      ggplot2::labs(y = sprintf("Cumulative quantity (%s)", unit), color = NULL, linetype = NULL, shape = NULL)
  }
  plot <- plot + ggplot2::scale_x_continuous(breaks = positions, labels = labels,
      guide = ggplot2::guide_axis(check.overlap = TRUE),
      expand = ggplot2::expansion(mult = if (show_gap_labels) 0.09 else 0.05)) +
    ggplot2::scale_y_continuous(labels = format_axis,
      expand = ggplot2::expansion(mult = if (show_gap_labels) 0.12 else 0.05)) +
    ggplot2::labs(x = "Period") +
    ggplot2::theme_minimal(base_size = if (expanded) 17 else 14) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom", strip.text = ggplot2::element_text(face = "bold"),
      axis.text = ggplot2::element_text(color = "#354656", size = ggplot2::rel(0.9)),
      axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 8)),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 8)))
  if (length(plans) > 1L) plot <- plot + ggplot2::facet_wrap(~plan, ncol = 1, scales = "fixed")
  plot
}

ap_results_server <- function(input, output, session, current) {
  comparison <- shiny::reactive({
    state <- current()
    shiny::req(state$value)
    rounding <- state$value$rounding
    candidate <- if (identical(rounding$status, "feasible")) rounding$plan else rounding$candidate
    rounded_name <- if (identical(rounding$status, "infeasible")) "Infeasible whole-worker candidate" else "Whole-worker plan"
    plans <- list("Original plan" = state$value$plan)
    if (!is.null(candidate) && !identical(rounding$status, "unchanged")) plans[[rounded_name]] <- candidate
    list(plans = plans, rounded_name = rounded_name, value = state$value, settings = state$request$settings)
  })

  plan_data <- function(plans, index) {
    labels <- c(period = "Period", workforce = "Workers", hired = "Hired", fired = "Fired",
      demand = "Demand", production = "In-house production", regular = "Regular production",
      overtime = "Overtime", subcontract = "Subcontracting", idle = "Idle capacity", inventory = "Inventory")
    used <- function(field) any(vapply(plans, function(plan) any(plan$rows[[field]] > 0), logical(1)))
    fields <- c("period", "workforce", "hired", "fired", "demand", "production",
      if (used("overtime")) c("regular", "overtime"), if (used("subcontract")) "subcontract",
      if (used("idle")) "idle", "inventory")
    stats::setNames(plans[[index]]$rows[fields], unname(labels[fields]))
  }

  split_data <- function(split, plan, currency) {
    setup <- split$annual_setup_cost
    setup_label <- sprintf("Annual setup cost (%s)", currency)
    data.frame(Period = plan$rows$period, split$allocations, stats::setNames(list(setup), setup_label), check.names = FALSE)
  }

  transport_data <- function(allocation, unit) {
    if (ncol(allocation) <= 15L) {
      return(data.frame("Supply source" = rownames(allocation), allocation, check.names = FALSE))
    }
    cells <- which(allocation > 0, arr.ind = TRUE)
    cells <- cells[order(cells[, 1L], cells[, 2L]), , drop = FALSE]
    data.frame("Supply source" = rownames(allocation)[cells[, 1L]],
      Destination = colnames(allocation)[cells[, 2L]],
      stats::setNames(list(allocation[cells]), sprintf("Allocated quantity (%s)", unit)), check.names = FALSE)
  }

  output$plan_results <- shiny::renderUI({
    if (is.null(current()$value)) return(NULL)
    info <- comparison()
    ns <- session$ns
    rounding <- info$value$rounding
    plans <- info$plans
    original <- plans[[1L]]
    rounded <- if (length(plans) > 1L) plans[[2L]]
    show_split <- !is.null(info$value$disaggregation)
    rounded_split <- info$value[["rounded_disaggregation"]]
    show_rounded_split <- !is.null(rounded_split) && !is.null(rounded)
    two_tables <- function(first, second = NULL, heading = NULL, rounded_heading = NULL) {
      shiny::fluidRow(
        shiny::column(if (is.null(second)) 12 else 6, shiny::h5("Original plan"), heading, DT::DTOutput(ns(first))),
        if (!is.null(second)) shiny::column(6, shiny::h5(info$rounded_name), rounded_heading, DT::DTOutput(ns(second))))
    }
    ending <- function(plan) {
      shiny::p(sprintf("Ending inventory %.7g %s", plan$ending_inventory, info$settings$unit))
    }
    split_notes <- function(split) {
      notes <- unique(split$notes[nzchar(split$notes)])
      if (length(notes)) shiny::p(class = "text-muted", paste(notes, collapse = " "))
    }
    shiny::tagList(
      shiny::h4("Period plans"),
      shiny::p(sprintf("Production, demand, inventory and capacity are in %s.", info$settings$unit)),
      if (identical(rounding$status, "infeasible")) {
        shiny::div(class = "alert alert-warning", shiny::strong("Whole-worker plan is infeasible. "), rounding$message)
      } else if (length(rounding$message) && nzchar(rounding$message)) {
        shiny::p(class = "text-muted", rounding$message)
      },
      two_tables("original_plan", if (!is.null(rounded)) "rounded_plan", ending(original),
        if (!is.null(rounded)) ending(rounded)),
      shiny::h4("Cost comparison"), DT::DTOutput(ns("plan_costs")),
      shiny::div(class = "pp-plan-chart-header",
        shiny::h4("Cumulative production and net demand"),
        shiny::div(class = "pp-plan-chart-tools",
          shiny::checkboxInput(ns("show_difference"), "Show difference"),
          shiny::actionButton(ns("expand_chart"), "Expand chart", icon = shiny::icon("expand"),
            class = "btn-sm", `aria-haspopup` = "dialog"))),
      shiny::plotOutput(ns("plan_plot"), height = if (is.null(rounded)) "365px" else "620px", fill = FALSE),
      shiny::p(class = "text-muted", shiny::textOutput(ns("plan_chart_note"), inline = TRUE)),
      if (!is.null(original$allocation)) shiny::tagList(
        shiny::h4("Transportation allocation"),
        shiny::p(sprintf("Allocated quantities are in %s. Unused capacity and ending inventory are separate destinations.", info$settings$unit)),
        two_tables("transport_original", if (!is.null(rounded$allocation)) "transport_rounded")),
      if (show_split) shiny::tagList(
        shiny::h4("Product family allocations"),
        shiny::p(sprintf("Allocations are in %s. Annual setup estimates are separate from the aggregate plan costs.", info$settings$unit)),
        two_tables("split_original", if (show_rounded_split) "split_rounded",
          split_notes(info$value$disaggregation), if (show_rounded_split) split_notes(rounded_split)),
        if (!is.null(info$value$rounded_disaggregation_error)) {
          shiny::div(class = "alert alert-warning", info$value$rounded_disaggregation_error)
        }))
  })

  output$original_plan <- DT::renderDT({
    ap_results_datatable(plan_data(comparison()$plans, 1L))
  }, server = FALSE)
  output$rounded_plan <- DT::renderDT({
    plans <- comparison()$plans
    shiny::req(length(plans) > 1L)
    ap_results_datatable(plan_data(plans, 2L))
  }, server = FALSE)
  output$plan_costs <- DT::renderDT({
    info <- comparison()
    labels <- c(hiring = "Hiring", firing = "Firing", holding = "Inventory holding",
      regular = "Regular time (units produced)", overtime = "Overtime premium", idle = "Idle capacity",
      subcontract = "Subcontracting")
    data <- data.frame("Cost item" = c(unname(labels), "Total cost"), check.names = FALSE)
    for (name in names(info$plans)) {
      plan <- info$plans[[name]]
      data[[sprintf("%s (%s)", name, info$settings$currency)]] <-
        c(colSums(plan$costs_by_period[names(labels)]), plan$total_cost)
    }
    ap_results_datatable(data, cost = TRUE)
  }, server = FALSE)
  chart <- function(expanded = FALSE, difference = isTRUE(input$show_difference)) {
    info <- comparison()
    ap_results_plot(info$plans, info$settings$unit, difference = difference, expanded = expanded)
  }
  chart_alt <- "Cumulative production and net demand by period, or their supply difference when Show difference is selected."
  output$plan_chart_note <- shiny::renderText(ap_chart_note(isTRUE(input$show_difference)))
  output$plan_plot <- shiny::renderPlot(chart(), alt = chart_alt)
  output$expanded_plan_plot <- shiny::renderPlot(chart(expanded = TRUE, difference = FALSE), alt = chart_alt)
  output$expanded_difference_plot <- shiny::renderPlot(chart(expanded = TRUE, difference = TRUE), alt = chart_alt)
  shiny::observeEvent(input$expand_chart, {
    comparison()
    ns <- session$ns
    difference <- isTRUE(input$show_difference)
    title <- if (difference) "Cumulative supply minus net demand" else "Cumulative production and net demand"
    plot_id <- if (difference) "expanded_difference_plot" else "expanded_plan_plot"
    dialog <- shiny::modalDialog(
      title = shiny::span(id = ns("expanded_chart_title"), title),
      shiny::div(class = "pp-plan-chart-canvas",
        shiny::plotOutput(ns(plot_id), height = "100%", fill = FALSE)),
      shiny::p(class = "text-muted pp-plan-chart-note", ap_chart_note(difference)),
      footer = shiny::modalButton("Close"), easyClose = TRUE)
    dialog <- shiny::tagAppendAttributes(dialog, class = "pp-plan-chart-modal",
      role = "dialog", `aria-modal` = "true", `aria-labelledby` = ns("expanded_chart_title"),
      `data-return-focus` = ns("expand_chart"))
    # Restore keyboard focus before Shiny removes the dialog from the page.
    dialog <- shiny::tagAppendChild(dialog, shiny::tags$script(shiny::HTML("
      $('#shiny-modal').one('hidden.bs.modal', function () {
        var trigger = document.getElementById(this.getAttribute('data-return-focus'));
        if (trigger) trigger.focus({preventScroll: true});
      });
    ")))
    shiny::showModal(dialog, session = session)
  }, ignoreInit = TRUE)
  output$transport_original <- DT::renderDT({
    info <- comparison()
    allocation <- info$plans[[1L]]$allocation
    shiny::req(!is.null(allocation))
    ap_results_datatable(transport_data(allocation, info$settings$unit))
  }, server = FALSE)
  output$transport_rounded <- DT::renderDT({
    info <- comparison()
    shiny::req(length(info$plans) > 1L)
    allocation <- info$plans[[2L]]$allocation
    shiny::req(!is.null(allocation))
    ap_results_datatable(transport_data(allocation, info$settings$unit))
  }, server = FALSE)
  output$split_original <- DT::renderDT({
    info <- comparison()
    split <- info$value$disaggregation
    shiny::req(!is.null(split))
    ap_results_datatable(split_data(split, info$plans[[1L]], info$settings$currency))
  }, server = FALSE)
  output$split_rounded <- DT::renderDT({
    info <- comparison()
    split <- info$value[["rounded_disaggregation"]]
    shiny::req(length(info$plans) > 1L, !is.null(split))
    ap_results_datatable(split_data(split, info$plans[[2L]], info$settings$currency))
  }, server = FALSE)
}
