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
  doubt <- 0
  starts <- critical <- integer()
  start <- 1L
  while (start <= n) {
    span <- seq.int(start, n)
    room <- cumsum(capacity[span])
    needed <- cumsum(required[span])
    need <- needed - stock
    need[abs(need) <= if (stock == 0 && doubt == 0) 0 else doubt + ap_residue(needed, stock)] <- 0
    ratio <- ifelse(room > 0, need / room, -Inf)
    if (!any(is.finite(ratio))) break
    level <- max(0, ratio)
    last <- if (level == 0) length(span) else max(which(ratio >= level * (1 - 1e-9)))
    starts <- c(starts, start)
    if (start + last - 1L < n) critical <- c(critical, start + last - 1L)
    made <- level * sum(capacity[span[seq_len(last)]])
    sold <- sum(demand[span[seq_len(last)]])
    doubt <- doubt + ap_residue(stock, made, sold)
    stock <- stock + made - sold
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

# Step 3 as the methods use it. A resource that is switched off has no ratio, limit or cost, whatever its boxes still hold.
ap_active_inputs <- function(boxes, overtime, idle, subcontract) list(
  allow_overtime = overtime, allow_idle = idle, allow_subcontract = subcontract,
  overtime_ratio = if (overtime) boxes$overtime_ratio else 0, overtime_limit = if (overtime) boxes$overtime_limit else "0",
  subcontract_limit = if (subcontract) boxes$subcontract_limit else "0", idle_cost = if (idle) boxes$idle_cost else 0)

# What the switched-on resources can give in each period. Two linear programs with equal values are the same plan.
ap_active_capacity <- function(active, settings) {
  capacity <- ap_review_capacity(active, settings)
  days <- settings$periods$days > 0
  list(overtime = if (capacity$ratio > 0) capacity$overtime * days else 0 * days,
    ratio = if (any(capacity$overtime[days] > 0)) capacity$ratio else 0, subcontract = capacity$subcontract,
    idle = active$allow_idle)
}

ap_compare_plans <- function(request) {
  settings <- request$settings
  payroll <- settings$regular_basis == "worker_day"
  chosen <- request$lp_step3
  boxes <- list(overtime_ratio = request$overtime_ratio_box, overtime_limit = request$overtime_box, subcontract_limit = request$subcontract_box,
    idle_cost = chosen$idle_cost)
  base <- utils::modifyList(list(settings = settings), ap_active_inputs(boxes, FALSE, FALSE, FALSE))
  critical <- ap_critical_periods(settings)$starts
  best <- tryCatch(ap_best_changes(settings, min(3L, nrow(settings$periods)), 1L)$sets[[1L]], error = identity)
  names_of <- function(set) if (length(set)) paste(settings$periods$period[set], collapse = ", ") else "no period"
  no_plan <- function(label, options, note) data.frame(Plan = label, Options = options, Original = NA_real_, Whole = NA_real_,
    Hired = NA_real_, Fired = NA_real_, Highest_stock = NA_real_, Unpaid_idle = FALSE, Extra = "", Note = note)
  run <- function(method, label, options, change = NULL, extra = list(), closed = character()) {
    item <- utils::modifyList(base, c(list(method = method), extra))
    item["change_periods"] <- list(change)
    # The transportation model does not price idle workers. With a payroll their pay is added for a fair comparison.
    wage <- if (payroll && startsWith(method, "transport_")) settings$costs[["regular"]] else 0
    tryCatch({
      value <- ap_run_review(item)
      plan <- if (value$rounding$status %in% c("unchanged", "feasible")) value$rounding$plan else NULL
      total <- function(plan) if (is.null(plan)) NA_real_ else plan$total_cost + sum(plan$rows$idle) * wage
      shown <- if (is.null(plan)) value$plan else plan
      data.frame(Plan = label, Options = options, Original = total(value$plan), Whole = total(plan), Hired = sum(shown$rows$hired),
        Fired = sum(shown$rows$fired), Highest_stock = max(shown$rows$inventory),
        # Idle workers that the plan keeps and whose time is in no cost item.
        Unpaid_idle = sum(shown$rows$idle) > 1e-9 * sum(shown$rows$idle + shown$rows$regular) && !(item$idle_cost > 0 || wage > 0),
        Extra = paste(closed[vapply(closed, function(name) sum(shown$rows[[c(overtime = "overtime", subcontracting = "subcontract")[[name]]]]) > 0,
          logical(1))], collapse = " and "), Note = if (is.null(plan)) value$rounding$message else "")
    }, error = function(e) no_plan(label, options, conditionMessage(e)))
  }
  # Linear programming exactly as step 3 is set, so the same plan has the same cost on both pages.
  active <- if (!is.null(chosen)) ap_active_inputs(boxes, chosen$allow_overtime, chosen$allow_idle, chosen$allow_subcontract)
  # The same resources as the transportation plan, so the two costs can be compared. Idle time costs the wage of a payroll, otherwise nothing.
  wage <- if (payroll) settings$costs[["regular"]] else 0
  free <- ap_active_inputs(utils::modifyList(boxes, list(idle_cost = wage)), TRUE, TRUE, TRUE)
  # Step 3 fills the wage in with four decimals.
  same_idle <- !is.null(active) && active$allow_idle && is.numeric(active$idle_cost) && isTRUE(active$idle_cost %in% c(wage, round(wage, 4)))
  capacity_of <- function(inputs) tryCatch(ap_active_capacity(inputs, settings), error = function(e) NULL)
  open <- capacity_of(free)
  merged <- is.null(active) || (same_idle && !is.null(open) && identical(capacity_of(active), open))
  # Resources that these plans use although linear programming does not use them in step 3.
  closed <- if (!is.null(active)) c("overtime", "subcontracting")[c(!active$allow_overtime && (is.null(open) || any(open$overtime > 0)),
    !active$allow_subcontract && (is.null(open) || any(open$subcontract > 0)))]
  difference <- c(closed, if (!is.null(active) && !active$allow_idle) "idle time")
  other_name <- paste0("Linear programming", if (length(difference)) paste0(", ", sub(", ([^,]*)$", " and \\1", paste(difference, collapse = ", ")), " allowed"),
    if (!is.null(active) && active$allow_idle && !same_idle) if (payroll) ", idle time at the daily wage" else ", idle time at no cost")
  limits_note <- paste0("Uses the overtime and subcontracting limits of step 3.",
    if (length(closed)) sprintf(" %s %s off in step 3 for linear programming.", sub("^(.)", "\\U\\1", paste(closed, collapse = " and "), perl = TRUE), if (length(closed) == 1L) "is" else "are"))
  allowed <- c("overtime", "idle time", "subcontracting")[c(active$allow_overtime, active$allow_idle, active$allow_subcontract)]
  table <- rbind(
    run("chase", "Chase", "Workforce follows demand"),
    run("level", "Level", "One workforce level"),
    run("mixed", "Mixed, critical months", paste("Changes in", names_of(critical)), critical),
    if (inherits(best, "error")) no_plan("Mixed, best periods", "", conditionMessage(best))
    else if (!identical(as.integer(best), as.integer(critical))) run("mixed", "Mixed, best periods", paste("Changes in", names_of(best)), best),
    if (!is.null(active)) run("lp", "Linear programming", sprintf("Workforce can change. As set in step 3: %s.",
      if (length(allowed)) paste("with", paste(allowed, collapse = ", ")) else "no overtime, idle time or subcontracting"), extra = active),
    if (is.null(active) || !merged) run("lp", other_name, sprintf("Workforce can change. Idle time is allowed%s. %s",
      if (payroll) " and costs the daily wage" else " at no cost", limits_note), extra = free, closed = closed),
    run("transport_optimal", "Transportation, minimum cost", paste("Workforce stays at the starting level.", limits_note),
      extra = ap_active_inputs(boxes, TRUE, FALSE, TRUE), closed = closed))
  # Rank by the plan that can be used in practice: whole workers.
  table[order(is.na(table$Whole), table$Whole, table$Original), , drop = FALSE]
}

ap_compare_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "pp-panel",
    shiny::div(class = "pp-lead", "Which plan is the cheapest for these data? All plans use the demand and costs of steps 1 and 2.",
      pp_help("The ranking uses whole workers. All plans go through the same cost calculation.",
        "If the regular time cost is a payroll, transportation also pays the idle workers. Linear programming uses the idle cost of step 3. A second linear programming row shows other resources when they are off in step 3.")),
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
        if (nzchar(value$Extra[best])) shiny::p(sprintf("This plan uses %s, which %s off in step 3 for linear programming.", value$Extra[best],
          if (grepl(" and ", value$Extra[best], fixed = TRUE)) "are" else "is"), {
            inside <- possible[!value$Unpaid_idle[possible] & !nzchar(value$Extra[possible])]
            if (length(inside)) sprintf("Without %s, %s is the cheapest: %s %s.", if (grepl(" and ", value$Extra[best], fixed = TRUE)) "them" else "it", value$Plan[inside[1L]], pp_tip_number(value$Whole[inside[1L]]), currency)
          }),
        if (value$Unpaid_idle[1L]) shiny::p(if (best > 1L) sprintf("%s looks cheaper (%s %s), but its idle workers are not paid.", value$Plan[1L], pp_tip_number(value$Whole[1L]), currency)
          else "This plan does not pay its idle workers.",
          if (identical(outcome()$request$settings$regular_basis, "worker_day")) "The idle cost in step 3 is 0. Enter the daily wage / K there to include their pay."
          else "The regular time cost is per unit. Enter it per worker per day, or an idle cost in step 3, to include their pay."))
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
