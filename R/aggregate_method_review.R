ap_method_choices <- list(
  "Heuristic plans" = c("Chase" = "chase", "Level" = "level", "Mixed" = "mixed"),
  "Optimization" = c("Linear programming" = "lp"),
  "Transportation" = c("North-West Corner" = "transport_northwest",
    "Cheapest Cell First" = "transport_least_cost", "Minimum Cost" = "transport_optimal")
)

ap_method_review_ui <- function(id, status = NULL) {
  ns <- shiny::NS(id)
  active <- "(input.method === 'disaggregation' ? input.source_method : input.method)"
  transport <- paste0("(", active, " || '').indexOf('transport_') === 0")
  lp <- paste0(active, " === 'lp'")
  overtime <- paste0(transport, " || (", lp, " && input.allow_overtime)")
  subcontract <- paste0(transport, " || (", lp, " && input.allow_subcontract)")
  shiny::div(class = "pp-panel",
    shiny::div(class = "pp-method-bar",
      shiny::selectInput(ns("method"), "Planning method",
        c(ap_method_choices, list("Disaggregation" = c("Square-root rule" = "disaggregation"))), selectize = FALSE, width = "300px"),
      shiny::uiOutput(ns("method_hint"), class = "pp-method-hint")),
    shiny::conditionalPanel("input.method === 'disaggregation'", ns = ns,
      shiny::selectInput(ns("source_method"), "Source plan for disaggregation", ap_method_choices),
      shiny::p("Double-click to enter each family's setup cost per run and annual usage. Minimum and maximum may stay blank."),
      DT::DTOutput(ns("families")),
      shiny::actionButton(ns("add_family"), "Add family"),
      shiny::actionButton(ns("remove_family"), "Remove last family")),
    shiny::conditionalPanel(paste0(active, " === 'mixed'"), ns = ns, class = "pp-options",
      shiny::h4("Cumulative net demand", pp_extra_mark()),
      pp_chart_ui(ns, "net_demand", "280px"),
      shiny::uiOutput(ns("critical_text")),
      shiny::selectizeInput(ns("change_periods"), "Periods when workforce can change", choices = character(), multiple = TRUE, width = "100%"),
      shiny::div(class = "pp-inline pp-suggest", shiny::actionButton(ns("use_critical"), "Use the critical months"),
        shiny::actionButton(ns("suggest"), "Suggest best periods"), pp_extra_mark(),
        shiny::numericInput(ns("max_changes"), "Most changes to try", 3, min = 0, step = 1, width = "150px"),
        shiny::uiOutput(ns("changes_note"), inline = TRUE),
        pp_help("Each selected period starts a new workforce level: the smallest constant level that covers cumulative net demand until the next change. Other periods keep the preceding workforce.",
          "The critical-month method levels the workforce up to the critical month and restarts in the next period.",
          "Suggest best periods calculates the total cost with whole workers for every combination.")),
      shiny::uiOutput(ns("suggestion"))),
    shiny::conditionalPanel(lp, ns = ns, class = "pp-options",
      shiny::div(class = "pp-checks", shiny::checkboxInput(ns("allow_overtime"), "Allow overtime"),
        shiny::checkboxInput(ns("allow_idle"), "Allow idle time"),
        shiny::checkboxInput(ns("allow_subcontract"), "Allow subcontracting")),
      shiny::conditionalPanel("input.allow_idle", ns = ns,
        shiny::numericInput(ns("idle_cost"), "Idle cost per unit of unused capacity", 0, min = 0),
        shiny::uiOutput(ns("idle_note")))),
    shiny::conditionalPanel(transport, ns = ns,
      shiny::p("Regular capacity uses the starting workforce in every period.")),
    shiny::conditionalPanel(paste0("(", overtime, ") || (", subcontract, ")"), ns = ns,
      shiny::p(class = "help-block", "Enter one limit for every period, or one limit per period separated by commas. Use a decimal point.")),
    shiny::div(class = "pp-grid",
      shiny::conditionalPanel(overtime, ns = ns, shiny::textInput(ns("overtime_limit"), "Overtime limit (planning units)", "0")),
      shiny::conditionalPanel(overtime, ns = ns, shiny::numericInput(ns("overtime_ratio"), "Overtime as a share of regular capacity", 1, min = 0)),
      shiny::conditionalPanel(subcontract, ns = ns, shiny::textInput(ns("subcontract_limit"), "Subcontracting limit (planning units)", "0"))),
    shiny::div(class = "pp-run", shiny::actionButton(ns("run_plan"), "Run plan", class = "btn-primary"), status))
}

ap_review_limits <- function(value, n, label) {
  fields <- trimws(strsplit(paste0(value, ",end"), ",", fixed = TRUE)[[1L]])
  values <- suppressWarnings(as.numeric(head(fields, -1L)))
  if (!length(values) %in% c(1L, n) || any(!is.finite(values) | values < 0)) {
    pp_stop(sprintf("Enter one non-negative %s limit or %d limits in period order.", label, n))
  }
  rep_len(values, n)
}

ap_method_review_server <- function(id, data_bundle, period_data, reset = NULL, example = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    output$method_hint <- shiny::renderUI({
      shiny::req(input$method)
      pp_plan_hint(input$method)
    })
    empty_family <- data.frame(family = "", setup_cost = NA_real_, annual_usage = NA_real_,
                               minimum = NA_real_, maximum = NA_real_, stringsAsFactors = FALSE)
    first_families <- rbind(transform(empty_family, family = "Family A"), transform(empty_family, family = "Family B"))
    family_data <- shiny::reactiveVal(first_families)
    family_redraw <- shiny::reactiveVal(0L)
    set_families <- function(data) { family_data(data); family_redraw(shiny::isolate(family_redraw()) + 1L) }
    pp_on_reset(reset, function() {
      set_families(first_families); suggestion(NULL); result(NULL)
      shiny::updateSelectizeInput(session, "change_periods", selected = character())
    })
    shiny::observeEvent(input$add_family, set_families(rbind(family_data(), empty_family)))
    shiny::observeEvent(input$remove_family, {
      data <- family_data()
      if (nrow(data) > 1L) set_families(head(data, -1L))
    })
    shiny::observeEvent(input$families_cell_edit, {
      edit <- input$families_cell_edit
      data <- family_data()
      row <- edit$row
      column <- edit$col + 1L
      shiny::req(row >= 1L, row <= nrow(data), column >= 1L, column <= ncol(data))
      value <- trimws(edit$value)
      if (column > 1L) {
        numeric_value <- suppressWarnings(as.numeric(value))
        if (nzchar(value) && is.na(numeric_value)) {
          shiny::showNotification("Enter a number or leave the cell empty.", type = "error")
          pp_show_cell(session, "families", edit, data[row, column])
          return()
        }
        value <- numeric_value
      }
      data[row, column] <- value
      family_data(data)
      pp_show_cell(session, "families", edit, data[row, column])
    }, priority = 5)
    output$families <- DT::renderDT({
      family_redraw()
      data <- shiny::isolate(family_data())
      names(data) <- c("Family", "Setup cost per run", "Annual usage", "Minimum", "Maximum")
      DT::datatable(data, rownames = FALSE, editable = "cell", selection = "none",
        callback = pp_edit_callback(session$ns("families")),
        options = list(ordering = FALSE, paging = FALSE, dom = "t"))
    }, server = FALSE)
    shiny::observe({
      periods <- tryCatch(period_data(), error = function(e) NULL)
      choices <- if (is.null(periods)) character() else stats::setNames(seq_len(nrow(periods)), periods$period)
      selected <- shiny::isolate(input$change_periods)
      shiny::updateSelectizeInput(session, "change_periods", choices = choices,
        selected = intersect(selected, unname(choices)))
    })
    request <- shiny::reactive({
      settings <- data_bundle()
      disaggregation <- identical(input$method, "disaggregation")
      method <- if (disaggregation) input$source_method else input$method
      lp <- identical(method, "lp")
      transport <- startsWith(method, "transport_")
      allow_overtime <- transport || (lp && isTRUE(input$allow_overtime))
      allow_idle <- lp && isTRUE(input$allow_idle)
      allow_subcontract <- transport || (lp && isTRUE(input$allow_subcontract))
      c(list(settings = settings, method = method,
        change_periods = if (identical(method, "mixed")) as.integer(input$change_periods),
        families = if (disaggregation) family_data()), ap_active_inputs(list(overtime_ratio = input$overtime_ratio,
          overtime_limit = input$overtime_limit, subcontract_limit = input$subcontract_limit, idle_cost = input$idle_cost),
          allow_overtime, allow_idle, allow_subcontract))
    })
    # Inputs of the comparison: the request plus the limits typed for the transportation method.
    compare_request <- shiny::reactive({
      box <- function(value, default) if (is.null(value)) default else value
      list(settings = data_bundle(), overtime_ratio_box = box(input$overtime_ratio, 1), overtime_box = box(input$overtime_limit, "0"),
        subcontract_box = box(input$subcontract_limit, "0"),
        lp_step3 = list(allow_overtime = isTRUE(input$allow_overtime), allow_idle = isTRUE(input$allow_idle),
          allow_subcontract = isTRUE(input$allow_subcontract), idle_cost = if (isTRUE(input$allow_idle)) input$idle_cost else 0))
    })

    # Idle time: with a payroll per worker-day, one unit of unused capacity costs payroll / K.
    idle_default <- shiny::reactive({
      settings <- tryCatch(data_bundle(), error = function(e) NULL)
      if (is.null(settings) || !identical(settings$regular_basis, "worker_day")) 0 else settings$costs[["regular"]]
    })
    filled <- 0
    shiny::observeEvent(idle_default(), {
      current <- input$idle_cost
      if (is.null(current) || is.na(current) || isTRUE(all.equal(current, filled))) shiny::updateNumericInput(session, "idle_cost", value = round(idle_default(), 4))
      filled <<- round(idle_default(), 4)
    })
    output$idle_note <- shiny::renderUI({
      settings <- tryCatch(data_bundle(), error = function(e) NULL)
      if (is.null(settings)) return(NULL)
      number <- function(x) format(x, digits = 8, trim = TRUE)
      shiny::p(class = "help-block", if (identical(settings$regular_basis, "worker_day"))
        sprintf("Filled automatically: daily wage %s / K %s = %s. You can change it.", number(settings$payroll), number(settings$k), number(round(idle_default(), 4)))
        else "The regular time cost is per unit, so the pay of idle workers is not counted. Enter an idle cost if your question gives one.")
    })

    # Mixed plan helpers
    plan_settings <- shiny::reactive(tryCatch(data_bundle(), error = function(e) NULL))
    critical <- shiny::reactive({ settings <- shiny::req(plan_settings()); ap_critical_periods(settings) })
    net_rows <- shiny::reactive({
      settings <- shiny::req(plan_settings())
      n <- nrow(settings$periods)
      net <- cumsum(settings$periods$demand) - settings$starting_inventory
      net[n] <- net[n] + settings$ending_inventory
      plan <- tryCatch(ap_segment_plan(settings, critical()$starts), error = function(e) NULL)
      data.frame(Position = seq_len(n), Period = settings$periods$period, Net = net, Days = cumsum(settings$periods$days),
        Production = if (is.null(plan)) NA_real_ else cumsum(plan$regular), Critical = seq_len(n) %in% critical()$critical)
    })
    pp_chart_server(input, output, session, "net_demand", "Cumulative net demand", function(size) {
      shiny::validate(shiny::need(!is.null(plan_settings()), "Complete steps 1 and 2 to see the chart."))
      rows <- net_rows()
      ticks <- unique(round(seq(1, nrow(rows), length.out = min(12L, nrow(rows)))))
      ggplot2::ggplot(rows, ggplot2::aes(Position)) +
        ggplot2::geom_line(ggplot2::aes(y = Production, colour = "Production of the critical-month plan"), linetype = "dashed", na.rm = TRUE) +
        ggplot2::geom_line(ggplot2::aes(y = Net, colour = "Cumulative net demand"), linewidth = 1) +
        ggplot2::geom_point(ggplot2::aes(y = Net, colour = "Cumulative net demand"), size = 2) +
        ggplot2::geom_point(data = rows[rows$Critical, , drop = FALSE], ggplot2::aes(y = Net, colour = "Critical month"), size = 4.5) +
        ggplot2::scale_colour_manual(values = c("Cumulative net demand" = "#24384b", "Production of the critical-month plan" = "#2166AC", "Critical month" = "#B35806")) +
        ggplot2::scale_x_continuous(breaks = ticks, labels = rows$Period[ticks]) +
        ggplot2::labs(x = "Period", y = plan_settings()$unit, colour = NULL) + ggplot2::theme_minimal(base_size = size) +
        ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank())
    }, function(x, panel) {
      rows <- net_rows()
      row <- rows[min(max(1L, round(x)), nrow(rows)), ]
      list(x = row$Position, lines = c(Period = row$Period, "Net demand" = pp_tip_number(row$Net),
        Production = if (is.finite(row$Production)) pp_tip_number(row$Production), if (row$Critical) c("Critical month" = "yes")))
    })
    output$critical_text <- shiny::renderUI({
      if (is.null(plan_settings())) return(NULL)
      info <- critical(); names <- plan_settings()$periods$period
      shiny::p(if (length(info$critical)) sprintf("Critical month%s: %s. Change the workforce in: %s.", if (length(info$critical) == 1L) "" else "s",
        paste(names[info$critical], collapse = ", "), paste(names[info$starts], collapse = ", "))
        else sprintf("Only the last period is critical, so one level from %s is enough.", names[info$starts[1L]]))
    })
    choose_periods <- function(set) shiny::updateSelectizeInput(session, "change_periods", selected = as.character(set))
    shiny::observeEvent(input$use_critical, if (!is.null(plan_settings())) choose_periods(critical()$starts))
    # The example also fills step 3. The critical months follow when its periods have arrived.
    example_waiting <- shiny::reactiveVal(FALSE)
    if (is.function(example)) shiny::observeEvent(example(), {
      values <- ap_example()
      for (field in names(values$limits)) shiny::updateTextInput(session, field, value = values$limits[[field]])
      shiny::updateNumericInput(session, "overtime_ratio", value = 1)
      set_families(values$families)
      example_waiting(TRUE)
    }, ignoreInit = TRUE)
    shiny::observe({
      shiny::req(example_waiting())
      settings <- shiny::req(plan_settings())
      values <- ap_example()
      shiny::req(identical(as.numeric(settings$periods$demand), as.numeric(values$periods$Demand)),
        isTRUE(all.equal(settings$k, values$values[["productivity"]])), settings$starting_inventory == values$values[["starting_inventory"]])
      choose_periods(critical()$starts)
      example_waiting(FALSE)
    }, priority = -10)
    # The number of changes to try starts at 3, or at the number of periods when the plan is shorter. A number that the
    # user typed stays, and a number outside the range is reported.
    horizon <- shiny::reactive({ periods <- tryCatch(period_data(), error = function(e) NULL); if (is.null(periods)) 0L else nrow(periods) })
    filled_changes <- 3L
    own_changes <- FALSE
    shiny::observeEvent(input$max_changes, own_changes <<- !isTRUE(input$max_changes == filled_changes))
    shiny::observeEvent(horizon(), {
      n <- horizon()
      if (!n) return()
      if (!own_changes) filled_changes <<- min(3L, n)
      shiny::updateNumericInput(session, "max_changes", max = n, value = if (!own_changes) filled_changes)
    })
    output$changes_note <- shiny::renderUI({
      n <- horizon()
      value <- input$max_changes
      if (!n || isTRUE(value >= 0 && value <= n && value == floor(value))) return(NULL)
      shiny::span(class = "text-danger", sprintf("Enter a whole number from 0 to %d, because the plan has %d period%s.", n, n, if (n == 1L) "" else "s"))
    })
    suggestion <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$suggest, {
      settings <- tryCatch(data_bundle(), error = identity)
      value <- if (inherits(settings, "error")) settings else tryCatch(shiny::withProgress(message = "Trying the combinations", value = 0.5,
        ap_best_changes(settings, input$max_changes)), error = identity)
      if (!inherits(value, "error")) choose_periods(value$sets[[1L]])
      suggestion(list(settings = settings, value = value))
    })
    output$suggestion <- shiny::renderUI({
      saved <- shiny::req(suggestion())
      if (inherits(saved$value, "error")) return(shiny::div(class = "alert alert-warning", conditionMessage(saved$value)))
      if (!identical(saved$settings, plan_settings())) return(shiny::p(class = "help-block", "Inputs changed. Click Suggest best periods again."))
      names <- saved$settings$periods$period
      shiny::div(class = "alert alert-info",
        shiny::p(sprintf("Best of %s combinations, whole workers:", format(saved$value$tried, big.mark = ","))),
        shiny::tags$ol(lapply(seq_along(saved$value$sets), function(i) shiny::tags$li(sprintf("%s: %s %s",
          if (length(saved$value$sets[[i]])) paste(names[saved$value$sets[[i]]], collapse = ", ") else "no change",
          pp_tip_number(saved$value$cost[i]), saved$settings$currency)))),
        shiny::p("Compares total cost for all combinations. It may differ from the critical-month method."))
    })
    result <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$run_plan, {
      selected <- tryCatch(request(), error = identity)
      value <- if (inherits(selected, "error")) selected else tryCatch(ap_run_review(selected), error = identity)
      result(if (inherits(value, "error")) list(request = selected, error = conditionMessage(value)) else
        list(request = selected, value = value))
    }, ignoreInit = TRUE)
    current <- shiny::reactive({
      computed <- result()
      if (is.null(computed)) return(list(message = "Choose a method and click Run plan."))
      selected <- tryCatch(request(), error = identity)
      if (!identical(computed$request, selected)) return(list(message = "Inputs changed. Run the plan again."))
      computed
    })
    output$review_status <- shiny::renderUI({
      state <- current()
      if (!is.null(state$message)) return(shiny::p(state$message))
      if (!is.null(state$error)) return(shiny::div(class = "alert alert-warning", state$error))
      plan <- state$value$plan
      rounding <- state$value$rounding
      currency <- state$request$settings$currency
      cost <- function(value) paste(formatC(value, format = "f", digits = 2, big.mark = ","), currency)
      stock <- function(value) sprintf("Ending inventory %.6g %s.", value, state$request$settings$unit)
      lines <- if (identical(rounding$status, "unchanged")) {
        list(shiny::div(shiny::strong("Plan cost: "), paste0(cost(plan$total_cost), ". ", stock(plan$ending_inventory))))
      } else list(
        shiny::div(shiny::strong("Original plan (fractional workers): "), paste0(cost(plan$total_cost), ". ", stock(plan$ending_inventory))),
        shiny::div(shiny::strong("Whole-worker plan: "), if (is.null(rounding$plan)) "not available, see the note below." else
          paste0(cost(rounding$plan$total_cost), ". ", stock(rounding$plan$ending_inventory))))
      shiny::div(class = "alert alert-success", lines)
    })
    ap_results_server(input, output, session, current)
    attr(current, "request") <- compare_request
    current
  })
}

ap_review_capacity <- function(request, settings) {
  n <- nrow(settings$periods)
  overtime <- ap_review_limits(request$overtime_limit, n, "overtime")
  subcontract <- ap_review_limits(request$subcontract_limit, n, "subcontracting")
  ratio <- request$overtime_ratio
  if (length(ratio) != 1L || !is.numeric(ratio) || !is.finite(ratio) || ratio < 0) {
    pp_stop("Enter a non-negative overtime capacity fraction.")
  }
  list(overtime = overtime, subcontract = subcontract, ratio = ratio)
}

ap_review_linear_plan <- function(request, settings = request$settings, workforce = NULL) {
  capacity <- ap_review_capacity(request, settings)
  ap_linear_plan(settings, allow_overtime = request$allow_overtime, allow_idle = request$allow_idle,
    allow_subcontract = request$allow_subcontract, overtime_limit = capacity$overtime,
    subcontract_limit = capacity$subcontract, idle_cost = request$idle_cost,
    overtime_ratio = capacity$ratio, workforce = workforce)
}

ap_run_review <- function(request) {
  settings <- request$settings
  method <- request$method
  raw <- switch(method,
    chase = ap_chase_plan(settings),
    level = ap_level_plan(settings),
    mixed = ap_mixed_plan(settings, request$change_periods),
    lp = ap_review_linear_plan(request), {
      capacity <- ap_review_capacity(request, settings)
      overtime <- pmin(capacity$overtime, capacity$ratio * settings$starting_workforce * settings$k * settings$periods$days)
      ap_transport_plan(settings, overtime_limit = overtime, subcontract_limit = capacity$subcontract,
        method = sub("^transport_", "", method))
    })
  plan <- tryCatch(ap_check_plan(settings, raw, idle_cost = request$idle_cost), error = function(e) {
    if (identical(method, "mixed") && !length(request$change_periods)) {
      pp_stop(paste(conditionMessage(e), "No period is selected under 'Periods when workforce can change',",
                    "so the workforce stays at the starting level in every period."))
    }
    stop(e)
  })
  split <- if (!is.null(request$families)) ap_disaggregate(plan$rows$production, request$families)
  rounding <- ap_round_plan(request, plan)
  rounded_split <- NULL
  rounded_split_error <- NULL
  if (!is.null(split) && rounding$status != "unchanged") {
    comparison <- if (!is.null(rounding$plan)) rounding$plan else rounding$candidate
    if (!is.null(comparison)) {
      rounded_split <- tryCatch(ap_disaggregate(comparison$rows$production, request$families), error = identity)
      if (inherits(rounded_split, "error")) {
        rounded_split_error <- conditionMessage(rounded_split)
        rounded_split <- NULL
      }
    }
  }
  list(plan = plan, rounding = rounding, disaggregation = split,
    rounded_disaggregation = rounded_split, rounded_disaggregation_error = rounded_split_error)
}
