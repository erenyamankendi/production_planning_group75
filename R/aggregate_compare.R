# Critical periods, the search for mixed plans and the comparison of all planning methods.

# Course rule: the critical period is the one with the largest ratio of cumulative net demand to cumulative
# capacity. The workforce is levelled up to it, and the count restarts in the next period.
ap_critical_periods <- function(settings) {
  demand <- settings$periods$demand
  capacity <- settings$k * settings$periods$days
  n <- length(demand)
  required <- demand
  required[n] <- required[n] + settings$ending_inventory
  stock <- settings$starting_inventory
  starts <- critical <- integer()
  start <- 1L
  while (start <= n) {
    span <- seq.int(start, n)
    room <- cumsum(capacity[span])
    ratio <- ifelse(room > 0, (cumsum(required[span]) - stock) / room, -Inf)
    if (!any(is.finite(ratio))) break
    level <- max(0, ratio)
    last <- if (level == 0) length(span) else max(which(ratio >= level * (1 - 1e-9)))
    starts <- c(starts, start)
    if (start + last - 1L < n) critical <- c(critical, start + last - 1L)
    stock <- stock + level * sum(capacity[span[seq_len(last)]]) - sum(demand[span[seq_len(last)]])
    start <- start + last
  }
  list(starts = starts, critical = critical)
}

ap_search_limit <- 5000L

# Total cost with whole workers for every set of at most max_changes periods in which the workforce may change.
ap_best_changes <- function(settings, max_changes = 3L, keep = 5L) {
  n <- nrow(settings$periods)
  max_changes <- pp_integer(max_changes, "Most workforce changes", 0L, n)
  if (sum(choose(n, 0:max_changes)) > ap_search_limit) {
    pp_stop(sprintf("%d periods with up to %d changes give too many combinations. Lower the number of changes.", n, max_changes))
  }
  sets <- unlist(lapply(0:max_changes, function(size) if (size == 0L) list(integer()) else
    utils::combn(n, size, simplify = FALSE)), recursive = FALSE)
  cost <- vapply(sets, function(set) tryCatch(
    ap_check_plan(settings, ap_segment_plan(settings, set, whole = TRUE))$total_cost, error = function(e) Inf), numeric(1))
  if (!any(is.finite(cost))) pp_stop("No combination meets the demand and the ending inventory rule. Allow more changes.")
  order <- order(cost, lengths(sets))
  order <- order[is.finite(cost[order])]
  # Equal costs come from extra periods that change nothing, so only the shortest set is listed.
  order <- utils::head(order[!duplicated(round(cost[order], 6))], keep)
  list(sets = sets[order], cost = cost[order], tried = length(sets))
}

ap_compare_plans <- function(request) {
  settings <- request$settings
  payroll <- settings$regular_basis == "worker_day"
  base <- utils::modifyList(request, list(families = NULL, allow_overtime = FALSE, allow_idle = FALSE, allow_subcontract = FALSE,
    overtime_ratio = 0, overtime_limit = "0", subcontract_limit = "0", idle_cost = 0))
  critical <- ap_critical_periods(settings)$starts
  best <- tryCatch(ap_best_changes(settings, min(3L, nrow(settings$periods)), 1L)$sets[[1L]], error = function(e) NULL)
  names_of <- function(set) if (length(set)) paste(settings$periods$period[set], collapse = ", ") else "no period"
  run <- function(method, label, options, change = NULL, extra = list()) {
    item <- utils::modifyList(base, c(list(method = method), extra))
    item["change_periods"] <- list(change)
    tryCatch({
      value <- ap_run_review(item)
      plan <- if (value$rounding$status %in% c("unchanged", "feasible")) value$rounding$plan else NULL
      total <- function(plan) if (is.null(plan)) NA_real_ else plan$total_cost +
        # The transportation model does not price idle workers. Their payroll is added for a fair comparison.
        if (payroll && startsWith(method, "transport_")) sum(plan$rows$idle) * settings$costs[["regular"]] else 0
      shown <- if (is.null(plan)) value$plan else plan
      data.frame(Plan = label, Options = options, Original = total(value$plan), Whole = total(plan), Hired = sum(shown$rows$hired),
        Fired = sum(shown$rows$fired), Highest_stock = max(shown$rows$inventory),
        # Idle workers that the plan keeps without paying them.
        Unpaid_idle = !payroll && sum(shown$rows$idle) > 1e-6, Note = if (is.null(plan)) value$rounding$message else "")
    }, error = function(e) data.frame(Plan = label, Options = options, Original = NA_real_, Whole = NA_real_, Hired = NA_real_,
      Fired = NA_real_, Highest_stock = NA_real_, Unpaid_idle = FALSE, Note = conditionMessage(e)))
  }
  limits <- list(overtime_ratio = request$overtime_ratio_box, overtime_limit = request$overtime_box, subcontract_limit = request$subcontract_box)
  # Linear programming exactly as step 3 is set, so the same plan has the same cost on both pages.
  chosen <- request$lp_step3
  free <- list(allow_overtime = TRUE, allow_subcontract = TRUE, allow_idle = TRUE,
    idle_cost = if (payroll) settings$costs[["regular"]] else 0)
  as_set <- !is.null(chosen) && (!chosen$allow_idle || !isTRUE(all.equal(chosen$idle_cost, free$idle_cost, tolerance = 1e-3)))
  allowed <- c("overtime", "idle time", "subcontracting")[c(chosen$allow_overtime, chosen$allow_idle, chosen$allow_subcontract)]
  table <- rbind(
    run("chase", "Chase", "Workforce follows demand"),
    run("level", "Level", "One workforce level"),
    run("mixed", "Mixed, critical months", paste("Changes in", names_of(critical)), critical),
    if (!is.null(best) && !identical(as.integer(best), as.integer(critical))) run("mixed", "Mixed, best periods", paste("Changes in", names_of(best)), best),
    if (as_set) run("lp", "Linear programming", sprintf("Workforce can change. As set in step 3: %s.",
      if (length(allowed)) paste("with", paste(allowed, collapse = ", ")) else "no overtime, idle time or subcontracting"), extra = c(limits, chosen)),
    # The same resources as the transportation plan, so the two costs can be compared.
    run("lp", if (as_set) "Linear programming, idle time allowed" else "Linear programming", "Workforce can change. Idle time is allowed. Uses the overtime and subcontracting limits of step 3.",
      extra = c(limits, free)),
    run("transport_optimal", "Transportation, minimum cost", "Workforce stays at the starting level. Uses the overtime and subcontracting limits of step 3.",
      extra = c(limits, list(allow_overtime = TRUE, allow_subcontract = TRUE))))
  # Rank by the plan that can be used in practice: whole workers.
  table[order(is.na(table$Whole), table$Whole, table$Original), , drop = FALSE]
}

ap_compare_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "pp-panel",
    shiny::div(class = "pp-lead", "Which plan is the cheapest for these data? All plans use the demand and costs of steps 1 and 2.",
      pp_help("The ranking uses whole workers. All plans go through the same cost calculation.",
        "If the regular time cost is a payroll, linear programming and transportation also pay the idle workers. Otherwise their idle time costs nothing.")),
    shiny::actionButton(ns("run"), "Compare plans", class = "btn-primary"),
    shiny::uiOutput(ns("answer")), DT::DTOutput(ns("table")))
}

ap_compare_server <- function(id, request, reset = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    outcome <- shiny::reactiveVal(NULL)
    pp_on_reset(reset, function() outcome(NULL))
    shiny::observeEvent(input$run, {
      selected <- tryCatch(request(), error = identity)
      outcome(list(request = selected, value = if (inherits(selected, "error")) selected else tryCatch(
        shiny::withProgress(message = "Comparing plans", value = 0.5, ap_compare_plans(selected)), error = identity)))
    })
    state <- shiny::reactive({
      saved <- outcome()
      if (is.null(saved)) return(NULL)
      now <- tryCatch(request(), error = identity)
      if (!inherits(saved$value, "error") && !identical(saved$request, now)) return(simpleError("Inputs changed. Click Compare plans again."))
      saved$value
    })
    output$answer <- shiny::renderUI({
      value <- state()
      if (is.null(value)) return(NULL)
      if (inherits(value, "error")) return(shiny::div(class = "alert alert-warning pp-gap", conditionMessage(value)))
      if (is.na(value$Whole[1])) return(shiny::div(class = "alert alert-warning pp-gap", "No method gives a feasible plan with whole workers."))
      # A plan that keeps idle workers without pay is not a fair winner, so it is only mentioned.
      possible <- which(!is.na(value$Whole))
      paid <- possible[!value$Unpaid_idle[possible]]
      best <- if (length(paid)) paid[1L] else possible[1L]
      currency <- outcome()$request$settings$currency
      shiny::tagList(shiny::div(class = "pp-answer-main pp-gap", sprintf("%s has the lowest cost: %s %s.", value$Plan[best],
        pp_tip_number(value$Whole[best]), currency)),
        if (value$Unpaid_idle[1L]) shiny::p(if (best > 1L) sprintf("%s looks cheaper (%s %s), but its idle workers are not paid.", value$Plan[1L], pp_tip_number(value$Whole[1L]), currency)
          else "This plan does not pay its idle workers.", "The regular time cost is per unit. Enter it per worker per day to include their pay."))
    })
    table <- shiny::reactive({ value <- state(); shiny::req(value, !inherits(value, "error")); value })
    output$table <- DT::renderDT({
      value <- table()
      currency <- outcome()$request$settings$currency
      failed <- is.na(value$Whole) & nzchar(value$Note)
      value$Options[failed] <- paste("No result.", value$Note[failed])
      data <- value[c("Plan", "Options", "Whole", "Original", "Hired", "Fired", "Highest_stock")]
      for (field in c("Hired", "Fired", "Highest_stock")) data[[field]] <- ap_format_number(data[[field]])
      names(data) <- c("Plan", "How it is set", sprintf("Whole workers (%s)", currency), sprintf("Fractional workers (%s)", currency),
        "Hired", "Fired", "Highest stock")
      DT::formatRound(DT::datatable(data, rownames = FALSE, selection = "none",
        options = list(dom = "t", ordering = FALSE, paging = FALSE, scrollX = TRUE,
          columnDefs = list(list(className = "dt-right", targets = 2:6)))), 3:4, 2)
    }, server = FALSE)
    table
  })
}
