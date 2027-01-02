# Findings B30, B31, B42, B50 and B51: aggregate planning. Run from any folder: Rscript tests/run_findings_aggregate.R
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])), "findings_helper.R"))
where <- findings_app()

make <- function(demand, days = rep(1, length(demand)), k = 10, workers = 1, open = 0, target = 0, mode = "minimum",
                 costs = c(hiring = 100, firing = 100, holding = 2, regular = 1, overtime = 1, subcontract = 2), payroll = NULL) {
  value <- list(periods = data.frame(period = paste0("P", seq_along(demand)), demand = demand, days = days), k = k,
    starting_workforce = workers, starting_inventory = open, ending_inventory = target, ending_mode = mode, costs = costs,
    regular_basis = if (is.null(payroll)) "unit" else "worker_day", unit = "units", currency = "USD")
  if (!is.null(payroll)) { value$payroll <- payroll; value$costs[["regular"]] <- payroll / k }
  value
}
request_of <- function(settings, method, ...) utils::modifyList(list(method = method, settings = settings, allow_overtime = FALSE,
  allow_subcontract = FALSE, allow_idle = FALSE, idle_cost = 0, overtime_ratio = 0, overtime_limit = "0", subcontract_limit = "0",
  change_periods = seq_len(nrow(settings$periods))), list(...))
# The review page with its own boxes. run() gives the cost of Run plan and the table of Compare plans.
review <- function(settings, code) {
  bundle <- shiny::reactiveVal(settings)
  code <- substitute(code); caller <- parent.frame()
  shiny::testServer(ap_method_review_server, args = list(data_bundle = function() bundle(), period_data = function() bundle()$periods), {
    clicks <- 0
    run <- function(...) {
      clicks <<- clicks + 1
      do.call(session$setInputs, c(list(...), list(run_plan = clicks)))
      state <- current()
      list(single = if (is.null(state$value)) state$error else state$value$plan$total_cost, table = ap_compare_plans(compare_request()))
    }
    run_inside(code, c(as.list(caller), list(bundle = bundle, run = run, session = session)), environment())
  })
}
row_of <- function(table, plan) { row <- table[table$Plan == plan, , drop = FALSE]; if (nrow(row) != 1L) stop(sprintf("%d rows named %s", nrow(row), plan)); row }
lp_row <- function(table) row_of(table, "Linear programming")

# ---- B30: a resource that is off in step 3 is not used by the linear programming plan of the comparison ----
check("B30 overtime that was switched off again: step 3 and the comparison both cost 120", review(make(20), {
  session$setInputs(method = "lp", allow_idle = TRUE, idle_cost = 0, allow_overtime = TRUE, overtime_ratio = 1, overtime_limit = "10",
    allow_subcontract = FALSE, subcontract_limit = "0")
  result <- run(allow_overtime = FALSE)
  same(result$single, 120); same(lp_row(result$table)$Original, 120); same(lp_row(result$table)$Whole, 120)
}))
check("B30 subcontracting that is off: both cost 120", review(make(20), {
  session$setInputs(method = "lp", allow_idle = TRUE, idle_cost = 0, allow_overtime = FALSE, overtime_ratio = 1, overtime_limit = "0",
    allow_subcontract = TRUE, subcontract_limit = "10")
  result <- run(allow_subcontract = FALSE)
  same(result$single, 120); same(lp_row(result$table)$Original, 120)
}))
check("B30 a cheaper plan with the switched-off resource is a separate row that says so", review(make(20), {
  session$setInputs(method = "lp", allow_idle = TRUE, idle_cost = 0, allow_overtime = FALSE, overtime_ratio = 1, overtime_limit = "10",
    allow_subcontract = FALSE, subcontract_limit = "0")
  table <- run()$table
  other <- table[startsWith(table$Plan, "Linear programming,"), ]
  same(nrow(other), 1L); same(other$Original, 30)
  has(other$Plan, "overtime"); has(other$Options, "off in step 3")
  has(row_of(table, "Transportation, minimum cost")$Options, "off in step 3")
}))
check("B30 all eight combinations of the three boxes give the step 3 cost", review(make(c(20, 14)), {
  session$setInputs(method = "lp", idle_cost = 0, overtime_ratio = 1, overtime_limit = "4", subcontract_limit = "3,5")
  seen <- numeric()
  for (i in 0:7) {
    result <- run(allow_overtime = bitwAnd(i, 1L) > 0, allow_idle = bitwAnd(i, 2L) > 0, allow_subcontract = bitwAnd(i, 4L) > 0)
    same(lp_row(result$table)$Original, result$single)
    seen <- c(seen, result$single)
  }
  if (length(unique(round(seen, 6))) < 4L) stop("the combinations do not differ, so the check proves nothing")
}))
check("B30 off, on and off again gives the same plan as the first time", review(make(20), {
  session$setInputs(method = "lp", allow_idle = TRUE, idle_cost = 0, overtime_ratio = 1, overtime_limit = "10", allow_subcontract = FALSE, subcontract_limit = "0")
  first <- run(allow_overtime = FALSE); on <- run(allow_overtime = TRUE); last <- run(allow_overtime = FALSE)
  same(c(first$single, on$single, last$single), c(120, 30, 120))
  same(c(lp_row(first$table)$Original, lp_row(on$table)$Original, lp_row(last$table)$Original), c(120, 30, 120))
  # With every resource of step 3 on, the two linear programs are the same plan and share one row.
  on_all <- run(allow_overtime = TRUE, allow_subcontract = TRUE)
  same(sum(startsWith(on_all$table$Plan, "Linear programming")), 1L)
}))
check("B30 an old limit in a closed box does not stop the plan of step 3", review(make(20), {
  session$setInputs(method = "lp", allow_idle = FALSE, idle_cost = 0, allow_overtime = FALSE, overtime_ratio = 1, overtime_limit = "5,10",
    allow_subcontract = FALSE, subcontract_limit = "0")
  result <- run()
  same(result$single, 120); same(lp_row(result$table)$Original, 120); same(lp_row(result$table)$Note, "")
  bad <- result$table[is.na(result$table$Whole), ]
  if (!nrow(bad)) stop("the plans that do use the limit should report it")
  has(bad$Note, "overtime limit")
}))
check("B30 a limit of zero or a closed ratio is no extra resource", review(make(20), {
  session$setInputs(method = "lp", allow_idle = TRUE, idle_cost = 0, allow_overtime = FALSE, overtime_ratio = 1, overtime_limit = "0",
    allow_subcontract = FALSE, subcontract_limit = "0")
  same(sum(startsWith(run()$table$Plan, "Linear programming")), 1L)
  same(sum(startsWith(run(overtime_ratio = 0, overtime_limit = "10")$table$Plan, "Linear programming")), 1L)
}))
check("B30 a passive box does not change the plan of step 3", review(make(c(20, 14)), {
  session$setInputs(method = "lp", allow_idle = TRUE, idle_cost = 0, allow_overtime = FALSE, overtime_ratio = 1, overtime_limit = "0",
    allow_subcontract = FALSE, subcontract_limit = "0")
  fields <- c("Original", "Whole", "Hired", "Fired", "Highest_stock", "Options")
  first <- lp_row(run()$table)[fields]
  for (limit in c("7", "1,2", "abc", "")) for (ratio in c(0, 2)) same(unlist(lp_row(run(overtime_limit = limit, overtime_ratio = ratio, subcontract_limit = limit)$table)[fields]), unlist(first))
  closed <- run(allow_idle = FALSE, idle_cost = NA)
  same(lp_row(closed$table)$Original, closed$single); same(lp_row(closed$table)$Note, "")
}))
check("B30 the answer names a resource that is off in step 3", {
  request <- list(settings = make(20), overtime_ratio_box = 1, overtime_box = "10", subcontract_box = "0",
    lp_step3 = list(allow_overtime = FALSE, allow_idle = TRUE, allow_subcontract = FALSE, idle_cost = 0))
  shiny::testServer(ap_compare_server, args = list(request = function() request), {
    session$setInputs(run = 1)
    text <- html_of(output$answer)
    has(text, "overtime"); has(text, "off in step 3"); has(text, "120")
  })
})

# ---- B31: whole workers are not raised by rounding residue in the carried stock ----
carried <- function(mode) { value <- make(c(10, 19), c(25, 25), 1.16, mode = mode); value$costs[["firing"]] <- 0; value }
for (method in c("chase", "mixed")) for (mode in c("minimum", "exact")) check(sprintf("B31 %s, %s: workers 1 and 0, cost 67", method, mode), {
  value <- ap_run_review(request_of(carried(mode), method))$rounding
  same(value$status, "feasible")
  rows <- value$plan$rows
  same(rows$workforce, c(1, 0)); same(rows$production, c(29, 0)); same(rows$inventory, c(19, 0)); same(value$plan$total_cost, 67)
})
check("B31 the search and the comparison give the same 67", {
  for (mode in c("minimum", "exact")) {
    same(ap_best_changes(carried(mode), 2)$cost[1L], 67)
    table <- ap_compare_plans(list(settings = carried(mode), overtime_ratio_box = 1, overtime_box = "0", subcontract_box = "0",
      lp_step3 = list(allow_overtime = FALSE, allow_idle = FALSE, allow_subcontract = FALSE, idle_cost = 0)))
    same(row_of(table, "Chase")$Whole, 67)
  }
})
check("B31 a real shortage of stock still needs a worker", {
  for (extra in c(1, 0.01, 1e-6, 1e-9)) {
    value <- carried("minimum"); value$periods$demand[2L] <- 19 + extra
    same(ap_segment_plan(value, 1:2, whole = TRUE)$workforce, c(1, 1))
  }
})
check("B31 a real demand of 1e-9 without stock needs one worker, no demand needs none", {
  same(ap_segment_plan(make(1e-9), 1L, whole = TRUE)$workforce, 1)
  same(ap_segment_plan(make(c(10, 1e-9)), 1:2, whole = TRUE)$workforce, c(1, 1))
  same(ap_segment_plan(make(0), 1L, whole = TRUE)$workforce, 0)
  same(ap_segment_plan(make(c(0, 0)), 1:2, whole = TRUE)$workforce, c(0, 0))
})
check("B31 closed periods and an ending target keep the exact count", {
  closed <- make(c(10, 9, 10, 3), c(25, 0, 0, 25), 1.16)
  same(ap_segment_plan(closed, c(1L, 4L), whole = TRUE)$workforce, c(1, 1, 1, 1))
  closed$periods$demand[4L] <- 0
  same(ap_segment_plan(closed, c(1L, 4L), whole = TRUE)$workforce, c(1, 1, 1, 0))
  target <- make(c(10, 9), c(25, 25), 1.16, target = 10)
  same(ap_segment_plan(target, 1:2, whole = TRUE)$workforce, c(1, 0))
  target$ending_inventory <- 10.5
  same(ap_segment_plan(target, 1:2, whole = TRUE)$workforce, c(1, 1))
})
check("B31 300 random plans with decimal K match exact counting in hundredths", {
  set.seed(2027)
  for (i in 1:300) {
    n <- sample(2:6, 1); k100 <- sample(c(101:399), 1); days <- sample(c(0, 5, 20, 25, 30), n, TRUE); days[1L] <- 25
    demand <- sample(0:60, n, TRUE)
    # Half of the cases end a period with exactly the stock that the next one needs.
    if (i %% 2 == 0L) { workers <- ceiling(demand[1L] * 100 / (k100 * 25)); left <- workers * k100 * 25 - demand[1L] * 100; demand[2L] <- left / 100 }
    whole <- integer(n); stock <- 0
    starts <- which(days > 0); need <- round(demand * 100)
    for (s in seq_along(starts)) {
      span <- starts[s]:(c(starts, n + 1L)[s + 1L] - 1L)
      short <- max(0, max(cumsum(need[span])) - stock)
      workers <- -((-short) %/% (k100 * days[starts[s]]))
      whole[span] <- workers; stock <- stock + workers * k100 * days[starts[s]] - sum(need[span])
    }
    got <- ap_segment_plan(make(demand, days, k100 / 100), starts, whole = TRUE)$workforce
    if (!identical(as.integer(got), as.integer(whole))) stop(sprintf("case %d: %s instead of %s", i, paste(got, collapse = ","), paste(whole, collapse = ",")))
  }
})

# ---- B42: an idle cost that is paid makes the plan a paid one ----
compare_answer <- function(request) {
  out <- NULL
  shiny::testServer(ap_compare_server, args = list(request = function() request), { session$setInputs(run = 1); out <<- list(text = html_of(output$answer), table = state()) })
  out
}
step3 <- function(settings, idle, cost, limit = "0") list(settings = settings, overtime_ratio_box = 1, overtime_box = limit, subcontract_box = "0",
  lp_step3 = list(allow_overtime = FALSE, allow_idle = idle, allow_subcontract = FALSE, idle_cost = cost))
check("B42 a plan that pays 5 idle units costs 10 and wins among the paid plans", {
  value <- compare_answer(step3(make(5), TRUE, 1))
  row <- lp_row(value$table)
  same(row$Whole, 10); same(row$Unpaid_idle, FALSE)
  has(value$text, "Linear programming has the lowest cost: 10.00")
  free <- value$table[value$table$Unpaid_idle, ]
  same(unique(free$Whole), 5); same(nrow(free), 2L)
  has(value$text, "5.00"); has(value$text, "not paid")
  has(free$Options, "no cost")
})
check("B42 idle time at no cost stays unpaid", {
  value <- compare_answer(step3(make(5), TRUE, 0))
  same(lp_row(value$table)$Unpaid_idle, TRUE)
  has(value$text, "has the lowest cost: 20.00")
})
check("B42 a plan without idle units is paid, whatever the idle cost", {
  for (cost in c(0, 1)) same(lp_row(compare_answer(step3(make(10), TRUE, cost))$table)$Unpaid_idle, FALSE)
})
check("B42 a payroll is paid once, for linear programming and for transportation", {
  # One worker for one day costs 30. The plan makes 5 units of 10, so the wage of the day is 30 and not more.
  value <- compare_answer(step3(make(5, payroll = 30), TRUE, 3))
  same(lp_row(value$table)$Whole, 30); same(lp_row(value$table)$Unpaid_idle, FALSE)
  transport <- row_of(value$table, "Transportation, minimum cost")
  same(transport$Whole, 30); same(transport$Unpaid_idle, FALSE)
  # The user can remove the pay. The idle worker is then unpaid, also with a payroll.
  value <- compare_answer(step3(make(5, payroll = 30), TRUE, 0))
  same(lp_row(value$table)$Whole, 15); same(lp_row(value$table)$Unpaid_idle, TRUE)
  lacks(value$text, "Enter it per worker per day")
})
check("B42 cost items add up to the total of every plan", {
  for (payroll in list(NULL, 30)) for (cost in c(0, 2)) for (method in c("lp", "transport_optimal")) {
    plan <- ap_run_review(request_of(make(c(5, 12), payroll = payroll), method, allow_idle = TRUE, idle_cost = cost, allow_overtime = TRUE,
      overtime_ratio = 1, overtime_limit = "5"))$plan
    same(sum(as.matrix(plan$costs_by_period)), plan$total_cost)
    same(sum(plan$costs_by_period$idle), sum(plan$rows$idle) * cost)
  }
})

# ---- B50: a large unused limit does not remove small shipments ----
transport <- function(demand, limit, method = "optimal", k = 1, unit = 1, ...) ap_transport_plan(make(demand * unit, k = k * unit, ...), subcontract_limit = limit * unit, method = method)
check("B50 demand 0.001 and 0.001 with a limit of 1,000,000 costs 0.002", {
  for (limit in c(0, 1e6, 1e9)) {
    plan <- transport(c(0.001, 0.001), limit)
    same(plan$regular, c(0.001, 0.001), 1e-12); same(plan$subcontract, c(0, 0), 0)
    same(plan$details$allocation_cost, 0.002, 1e-12)
    same(ap_check_plan(make(c(0.001, 0.001), k = 1), plan)$total_cost, 0.002, 1e-12)
    same(plan$idle, c(0.999, 0.999), 1e-9)
  }
})
check("B50 unused capacity of a small source is shown next to a large one", {
  plan <- transport(c(0.001, 0.001), 1e6, k = 0.0015)
  same(plan$idle, c(0.0005, 0.0005), 1e-12)
})
check("B50 the plan does not depend on the unit, from 1e-6 to 1e6", {
  for (unit in 10^c(-6, -3, 0, 3, 6)) for (method in c("optimal", "least_cost", "northwest")) {
    plan <- transport(c(8, 14, 6), 5, method, k = 10, unit = unit)
    same(sum(plan$regular + plan$overtime + plan$subcontract) / unit, 28, 1e-9)
    if (method == "optimal") same(plan$details$allocation_cost / unit, 8 + 10 + 2 * (2 + 1) + 2 * 1 + 6, 1e-9)
  }
})
check("B50 a small and a large demand are both delivered", {
  for (small in c(1e-3, 1e-5)) {
    plan <- transport(c(small, 1e5, small), 1e6, k = 1e6)
    same(unname(colSums(plan$allocation)[1:3]) / c(small, 1e5, small), c(1, 1, 1), 1e-9)
    same(plan$subcontract, c(0, 0, 0), 0)
  }
})
check("B50 sums such as 0.1 + 0.1 + 0.1 leave no shipment behind", {
  for (method in c("optimal", "least_cost", "northwest")) {
    settings <- make(c(0, 0, 0.3), k = 0.1)
    plan <- ap_transport_plan(settings, overtime_limit = 0.1, subcontract_limit = 0.1, method = method)
    used <- plan$allocation[plan$allocation > 0]
    if (any(used < 1e-9)) stop(sprintf("%s ships %g", method, min(used)))
  }
})
check("B50 120 random plans: balances, capacity and cost hold, and a large limit changes nothing when it is not used", {
  set.seed(50)
  for (i in 1:120) {
    n <- sample(2:5, 1); unit <- 10^sample(-3:3, 1); demand <- sample(0:30, n, TRUE) * unit
    settings <- make(demand, k = 20 * unit, workers = 1, open = sample(0:5, 1) * unit)
    settings$costs[["subcontract"]] <- 50
    plan <- tryCatch(ap_transport_plan(settings, 15 * unit, 0, method = "optimal"), error = function(e) NULL)
    if (is.null(plan)) next
    large <- ap_transport_plan(settings, 15 * unit, 1e7 * unit, method = "optimal")
    same(large$details$allocation_cost / unit, plan$details$allocation_cost / unit, 1e-9)
    same(large$subcontract / unit, numeric(n), 1e-9)
    same(unname(colSums(large$allocation)[seq_len(n)]) / unit, demand / unit, 1e-9)
    if (any(rowSums(large$allocation)[-1L] > large$details$supply[-1L] * (1 + 1e-9))) stop("capacity exceeded")
  }
})

# ---- B51: the number of changes to try follows the number of periods ----
suggest_page <- function(n, code) {
  seen <- new.env(); session <- recording_session(seen)
  bundle <- shiny::reactiveVal(make(rep(c(20, 10), length.out = n), workers = 2))
  code <- substitute(code); caller <- parent.frame()
  shiny::testServer(ap_method_review_server, args = list(data_bundle = function() { if (is.null(bundle())) pp_stop("Add periods first."); bundle() },
    period_data = function() { if (is.null(bundle())) pp_stop("Add periods first."); bundle()$periods }), session = session, {
    clicks <- 0
    # A browser sends back the value that the server selects.
    browser <- function() { value <- get0("max_changes", seen, inherits = FALSE); if (!is.null(value)) { rm("max_changes", envir = seen); session$setInputs(max_changes = as.numeric(value)) }; input$max_changes }
    horizon <- function(size) { bundle(if (size > 0L) make(rep(c(20, 10), length.out = size), workers = 2)); session$flushReact(); browser() }
    suggest <- function() { clicks <<- clicks + 1; session$setInputs(suggest = clicks); html_of(output$suggestion) }
    session$setInputs(method = "mixed", max_changes = 3)
    run_inside(code, c(as.list(caller), list(browser = browser, horizon = horizon, suggest = suggest, session = session)), environment())
  })
}
for (n in c(1L, 2L, 3L, 6L)) check(sprintf("B51 %d period%s: the suggestion works with the value that is filled in", n, if (n == 1L) "" else "s"), suggest_page(n, {
  same(browser(), min(3, n))
  has(suggest(), "Best of")
}))
check("B51 the value follows a shorter and a longer plan", suggest_page(6L, {
  same(c(browser(), horizon(1L), horizon(2L), horizon(6L)), c(3, 1, 2, 3))
}))
check("B51 a value of the user stays, also 0", suggest_page(6L, {
  browser(); session$setInputs(max_changes = 0)
  same(c(horizon(2L), horizon(6L)), c(0, 0)); has(suggest(), "Best of 1 combination")
  session$setInputs(max_changes = 5)
  same(horizon(2L), 5); has(suggest(), "between 0 and 2"); has(html_of(output$changes_note), "0 to 2")
  same(horizon(6L), 5); has(suggest(), "Best of")
}))
check("B51 a wrong value is reported and an empty plan stops the search", suggest_page(3L, {
  browser()
  for (wrong in list(-1, 1.5, 4, NA_real_)) { session$setInputs(max_changes = wrong); has(suggest(), "between 0 and 3") }
  horizon(0L); has(suggest(), "Add periods first.")
}))
check("B51 too many combinations has its own message", {
  has(message_of(ap_best_changes(make(rep(10, 30)), 6)), "too many combinations")
  has(message_of(ap_best_changes(make(c(50, 10), workers = 0), 0)), "No combination meets the demand")
})

findings_finish()
