# Aggregate Planning method references and Shiny calculation wiring.
local({
  arg <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  app <- dirname(dirname(normalizePath(arg)))
  version <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1L]][1L], sep = ".")
  .libPaths(c(file.path(dirname(app), ".R-library"),
    file.path(Sys.getenv("USERPROFILE"), "AppData", "Local", "R", "win-library", version), .libPaths()))
  for (path in list.files(file.path(app, "R"), pattern = "[.]R$", full.names = TRUE)) sys.source(path, envir = environment())

  close_to <- function(actual, expected, tolerance = 1e-8) {
    stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected), tolerance = tolerance)))
  }
  fails <- function(expression, message) {
    error <- tryCatch({ force(expression); NULL }, error = identity)
    stopifnot(inherits(error, "error"), grepl(message, conditionMessage(error), fixed = TRUE))
  }
  settings <- function(demand, days = rep(1, length(demand)), workforce = 1, opening = 0,
                       ending = 0, rule = "minimum", k = 1, costs = numeric(6L)) {
    list(periods = data.frame(period = paste("P", seq_along(demand)), demand = demand, days = days),
      starting_workforce = workforce, starting_inventory = opening, ending_inventory = ending,
      ending_mode = rule, k = k, costs = setNames(costs, names(ap_cost_labels)), unit = "units", currency = "USD")
  }

  unit_data <- data.frame(Period = "P1", "Demand (units)" = 15, "Working Days [days]" = 1, check.names = FALSE)
  stopifnot(identical(ap_detect_units(unit_data, "Demand (units)", "Working Days [days]"),
    c(demand = "units", days = "days")))
  unit_data[["Demand Units"]] <- "boxes"
  stopifnot(ap_detect_units(unit_data, "Demand (units)", "Working Days [days]")[["demand"]] == "")
  # Turkish headers find the same roles as English ones, in any session locale.
  turkish <- data.frame(a = "Ocak", b = 1, c = 22, d = "adet")
  names(turkish) <- c("D\u00f6nem", "Talep", "\u00c7al\u0131\u015fma g\u00fcn\u00fc", "Talep birimi")
  stopifnot(identical(unname(ap_guess_columns(turkish)), names(turkish)[1:3]),
    identical(ap_detect_units(turkish, "Talep", names(turkish)[3]), c(demand = "units", days = "days")),
    identical(ap_header_key(c("\u0130\u015f g\u00fcn\u00fc", "Y\u0131l", "Caf\u00e9 (\u20ac)")), c("isgunu", "yil", "caf")))
  cat("PASS unit suffixes stay distinct from explicit unit metadata; Turkish headers are recognised.\n")

  basic <- settings(c(30, 10, 20), k = 10)
  chase <- ap_check_plan(basic, ap_chase_plan(basic))
  close_to(chase$rows$workforce, c(3, 1, 2))
  close_to(chase$rows$inventory, c(0, 0, 0))
  level <- ap_check_plan(basic, ap_level_plan(basic))
  close_to(level$rows$workforce, c(3, 3, 3))
  close_to(level$rows$inventory, c(0, 20, 30))
  exact <- basic
  exact$ending_mode <- "exact"
  fails(ap_check_plan(exact, ap_level_plan(exact)), "cannot meet the exact target")
  mixed <- ap_check_plan(exact, ap_linear_plan(exact, change_periods = c(1L, 3L)))
  close_to(mixed$rows$workforce, c(3, 3, 0))
  closed <- settings(c(5, 5), c(1, 0), k = 10)
  close_to(ap_check_plan(closed, ap_chase_plan(closed))$rows$production, c(10, 0))
  cat("PASS chase, level, mixed, closed periods and exact target handling.\n")

  densepack <- settings(c(1280, 640, 900, 1200, 2000, 1400), c(20, 24, 18, 26, 22, 15),
    workforce = 300, opening = 500, ending = 600, rule = "exact", k = 245 / (76 * 22),
    costs = c(500, 1000, 80, 0, 0, 0))
  lp <- ap_check_plan(densepack, ap_linear_plan(densepack))
  close_to(lp$total_cost, 379292.22, tolerance = 1e-7)
  close_to(lp$ending_inventory, 600)
  stopifnot(lp$rows$hired[6] == 0, lp$rows$fired[6] == 0)
  close_to(lp$rows$cumulative_net_demand, c(780, 1420, 2320, 3520, 5520, 7520))
  overtime <- settings(15, rule = "exact", k = 10, costs = c(0, 0, 0, 2, 3, 4))
  overtime_raw <- ap_linear_plan(overtime, allow_overtime = TRUE, overtime_limit = 5,
    workforce = 1, overtime_ratio = 0.5)
  close_to(overtime_raw$overtime, 5)
  close_to(ap_check_plan(overtime, overtime_raw)$total_cost, 45)
  fails(ap_linear_plan(overtime, allow_overtime = TRUE, overtime_limit = 5,
    workforce = 1, overtime_ratio = 0.4), "No feasible linear plan")
  idle <- settings(4, rule = "exact", k = 10, costs = c(0, 0, 0, 2, 3, 4))
  idle_raw <- ap_linear_plan(idle, allow_idle = TRUE, idle_cost = 1, workforce = 1)
  close_to(idle_raw$idle, 6)
  close_to(ap_check_plan(idle, idle_raw, idle_cost = 1)$total_cost, 14)
  subcontract <- settings(7, days = 0)
  subcontract_raw <- ap_linear_plan(subcontract, allow_subcontract = TRUE, subcontract_limit = 7, workforce = 1)
  close_to(subcontract_raw$subcontract, 7)
  cat("PASS Densepack LP, overtime cap, idle time and subcontracting.\n")

  transport <- settings(c(1, 3), workforce = 2, opening = 1, ending = 1, costs = c(0, 0, 1, 4, 2, 9))
  transport_costs <- vapply(c("northwest", "least_cost", "optimal"), function(method) {
    ap_check_plan(transport, ap_transport_plan(transport, overtime_limit = 2,
      subcontract_limit = 2, method = method))$total_cost
  }, numeric(1))
  close_to(transport_costs, c(25, 19, 19))
  greedy_gap <- settings(c(1, 0), workforce = 2, opening = 2, ending = 2, costs = c(0, 0, 5, 1, 0, 0))
  close_to(ap_check_plan(greedy_gap, ap_transport_plan(greedy_gap, method = "least_cost"))$total_cost, 22)
  close_to(ap_check_plan(greedy_gap, ap_transport_plan(greedy_gap, method = "optimal"))$total_cost, 16)
  # The solver leaves residue near 6e-13 on this course example. It is not subcontracted supply.
  course <- settings(c(1200, 1800, 1000, 1400), days = c(20, 22, 18, 21), workforce = 120, opening = 300, ending = 400,
                     k = 0.4, costs = c(800, 1200, 10, 187.5, 40, 260))
  unused <- ap_transport_plan(course, overtime_limit = 1000, subcontract_limit = 1000, method = "optimal")
  stopifnot(all(unused$subcontract == 0), all(unused$allocation == 0 | unused$allocation > 1e-6))
  close_to(ap_check_plan(course, unused)$total_cost, 1100330)
  cat("PASS transportation starting plans, verified minimum and carrying cost reconciliation.\n")

  families <- data.frame(family = c("A", "B"), setup_cost = c(1, 4), annual_usage = c(100, 100))
  split <- ap_disaggregate(300, families)
  close_to(split$allocations, c(100, 200))
  close_to(split$annual_setup_cost, 3)
  families$maximum <- c(Inf, 180)
  close_to(ap_disaggregate(300, families)$allocations, c(120, 180))
  stopifnot(is.na(ap_disaggregate(0, families)$annual_setup_cost))
  cat("PASS square-root rule and binding family bounds.\n")

  review <- function(settings, method = "lp", idle = FALSE, idle_cost = 0, families = NULL) {
    ap_run_review(list(settings = settings, method = method, allow_overtime = FALSE, allow_idle = idle,
      allow_subcontract = FALSE, overtime_limit = "0", subcontract_limit = "0", overtime_ratio = 0,
      idle_cost = idle_cost, families = families))
  }
  densepack_exact <- review(densepack)
  stopifnot(densepack_exact$rounding$status == "infeasible", is.null(densepack_exact$rounding$plan))
  close_to(densepack_exact$plan$total_cost, 379292.222835)
  close_to(densepack_exact$rounding$candidate$rows$workforce, c(rep(273, 4), 738, 738))
  close_to(densepack_exact$rounding$candidate$ending_inventory, 601.4413875598)
  close_to(densepack_exact$rounding$candidate$total_cost, 379613.8755981)
  densepack_minimum <- densepack
  densepack_minimum$ending_mode <- "minimum"
  rounded_densepack <- review(densepack_minimum)$rounding
  stopifnot(rounded_densepack$status == "feasible")
  close_to(rounded_densepack$plan$ending_inventory, 601.4413875598)
  close_to(rounded_densepack$plan$total_cost, 379613.8755981)

  fractional <- settings(15, rule = "exact", k = 10, costs = c(5, 0, 1, 2, 0, 0))
  with_idle <- review(fractional, idle = TRUE, idle_cost = 0.5)
  close_to(with_idle$plan$total_cost, 32.5)
  stopifnot(with_idle$rounding$status == "feasible")
  close_to(with_idle$rounding$plan$rows$workforce, 2)
  close_to(with_idle$rounding$plan$rows$idle, 5)
  close_to(with_idle$rounding$plan$total_cost, 37.5)
  close_to(with_idle$rounding$plan$ending_inventory, 0)
  rounded_chase <- review(fractional, method = "chase")$rounding
  stopifnot(rounded_chase$status == "infeasible")
  close_to(rounded_chase$candidate$total_cost, 50)
  close_to(rounded_chase$candidate$ending_inventory, 5)
  stopifnot(review(basic, method = "level")$rounding$status == "unchanged")
  small_workforce <- review(settings(1, k = 1e9), method = "chase")$rounding
  stopifnot(small_workforce$status == "feasible")
  close_to(small_workforce$plan$rows$workforce, 1)

  fractional$ending_mode <- "minimum"
  family_with_cap <- data.frame(family = "A", setup_cost = 1, annual_usage = 10, maximum = 15)
  with_family <- review(fractional, method = "chase", families = family_with_cap)
  close_to(with_family$disaggregation$allocations, 15)
  stopifnot(with_family$rounding$status == "feasible", is.null(with_family$rounded_disaggregation),
    grepl("cannot accommodate", with_family$rounded_disaggregation_error, fixed = TRUE))
  cat("PASS rounded Densepack, exact and minimum targets, idle time and family allocation limits.\n")

  chart_inputs <- settings(c(8, 22, 11), workforce = 1, opening = 4, ending = 2, rule = "exact",
    k = 10, costs = c(5, 3, 1, 2, 1, 6))
  chart_plan <- ap_check_plan(chart_inputs, list(workforce = c(1, 2, 1), regular = c(6, 20, 8),
    overtime = c(0, 2, 0), subcontract = c(0, 0, 3), idle = c(4, 0, 2)), idle_cost = 0.5)
  close_to(cumsum(chart_plan$rows$production), c(6, 28, 36))
  close_to(chart_plan$rows$cumulative_supply, c(6, 28, 39))
  close_to(chart_plan$rows$cumulative_net_demand, c(4, 26, 39))
  close_to(colSums(chart_plan$costs_by_period), c(5, 3, 6, 72, 2, 3, 18))
  close_to(chart_plan$total_cost, 109)
  cat("PASS cumulative supply, net demand, inventory and seven cost items reconcile.\n")

  html <- htmltools::renderTags(aggregate_planning_ui("aggregate"))$html
  stopifnot(grepl("aggregate-methods-run_plan", html, fixed = TRUE))
  shiny::testServer(ap_method_review_server, args = list(
    data_bundle = shiny::reactive(basic), period_data = shiny::reactive(basic$periods)), {
    session$setInputs(method = "chase", run_plan = 0)
    session$setInputs(run_plan = 1)
    close_to(current()$value$plan$rows$workforce, c(3, 1, 2))
    session$setInputs(method = "level")
    stopifnot(identical(current()$message, "Inputs changed. Run the plan again."))
    session$setInputs(run_plan = 2)
    close_to(current()$value$plan$rows$workforce, c(3, 3, 3))
    session$setInputs(method = "disaggregation", source_method = "chase")
    for (row in 1:2) {
      session$setInputs(families_cell_edit = list(row = row, col = 1L, value = as.character(row^2)))
      session$setInputs(families_cell_edit = list(row = row, col = 2L, value = "100"))
    }
    session$setInputs(run_plan = 3)
    close_to(current()$value$disaggregation$allocations[1, ], c(10, 20))
    # Mixed plan from the selectize choices: periods 1 and 3 start new levels (3 workers, then none needed).
    session$setInputs(method = "mixed", change_periods = c("1", "3"), run_plan = 4)
    close_to(current()$value$plan$rows$workforce, c(3, 3, 0))
  })
  cat("PASS Shiny method preview, edited family inputs and stale result handling.\n")

  # Screen numbers: whole numbers without padded zeros, 7 significant digits, solver residue shown as 0.
  stopifnot(identical(ap_format_number(c(1, 2, 3)), c("1", "2", "3")),
    identical(ap_format_number(c(30, 26.598639456, 0, 5.684342e-14, 1855, NA)), c("30", "26.5986", "0", "0", "1,855", "")),
    identical(ap_format_number(c(-93.323825123, 36.6178591)), c("-93.3238", "36.6179")),
    identical(ap_format_number(c(0.00012345, 1)), c("0.00012345", "1")), identical(ap_format_number(c(0.000012345, 1)), c("1.2345e-05", "1")))
  table <- ap_results_datatable(data.frame(Rank = c(1, 2), Site = c("North", "South"), Score = c(578519.42, 582632.2)))
  stopifnot(identical(table$x$data$Rank, c("1", "2")), identical(table$x$data$Score, c("578,519.4", "582,632.2")))
  # A mixed plan without workforce-change periods explains why it is infeasible.
  short <- settings(c(30, 10, 20), k = 1)
  fails(ap_run_review(list(settings = short, method = "mixed", change_periods = integer(), allow_overtime = FALSE,
    allow_idle = FALSE, allow_subcontract = FALSE, overtime_ratio = 0, overtime_limit = "0", subcontract_limit = "0",
    idle_cost = 0)), "No period is selected under 'Periods when workforce can change'")
  cat("PASS result tables show plain numbers and the mixed plan names its missing setting.\n")

  # Course midterm study solutions, problems 13-15: K = 0.4, I0 = 300, I4 = 400, W0 = 120,
  # hiring 800, firing 1200, holding 10 per unit per month, payroll 75 per worker-day (= 75 / K per unit).
  course <- settings(c(1200, 1800, 1000, 1400), c(20, 22, 18, 21), workforce = 120, opening = 300,
    ending = 400, k = 0.4, costs = c(800, 1200, 10, 75 / 0.4, 0, 0))
  course_review <- function(method, change = NULL) ap_run_review(list(settings = course, method = method,
    change_periods = change, allow_overtime = FALSE, allow_idle = FALSE, allow_subcontract = FALSE,
    overtime_ratio = 0, overtime_limit = "0", subcontract_limit = "0", idle_cost = 0))
  level_course <- course_review("level")
  close_to(level_course$plan$rows$workforce, rep(5500 / (0.4 * 81), 4))
  close_to(level_course$rounding$plan$rows$workforce, rep(170, 4))
  close_to(level_course$rounding$plan$rows$production, c(1360, 1496, 1224, 1428))
  close_to(level_course$rounding$plan$rows$inventory, c(460, 156, 380, 408))
  close_to(level_course$rounding$plan$total_cost, 40000 + 14040 + 170 * 81 * 75)
  # Problem 14: the netting rule rounds each month up after the stock left by earlier rounding.
  chase_course <- course_review("chase")
  close_to(chase_course$plan$rows$workforce, c(900 / 8, 1800 / 8.8, 1000 / 7.2, 1800 / 8.4))
  rounded <- chase_course$rounding$plan$rows
  close_to(rounded$workforce, c(113, 205, 138, 215))
  close_to(rounded$hired, c(0, 92, 0, 77))
  close_to(rounded$fired, c(7, 0, 67, 0))
  close_to(rounded$production, c(904, 1804, 993.6, 1806))
  close_to(rounded$inventory, c(4, 8, 1.6, 407.6))
  close_to(chase_course$rounding$plan$total_cost, 169 * 800 + 74 * 1200 + (21.2 + 400) * 10 + 13769 * 75)
  close_to(chase_course$rounding$plan$total_cost, 1260887)
  stopifnot(grepl("stock left by rounding", chase_course$rounding$message, fixed = TRUE))
  # Problem 15: changes in January and March. Each level covers cumulative net demand until the next change.
  mixed_course <- course_review("mixed", c(1L, 3L))
  close_to(mixed_course$plan$rows$workforce, c(rep(2700 / 16.8, 2), rep(2800 / 15.6, 2)))
  close_to(mixed_course$rounding$plan$rows$workforce, c(161, 161, 180, 180))
  close_to(mixed_course$rounding$plan$rows$production, c(1288, 1416.8, 1296, 1512))
  close_to(mixed_course$rounding$plan$rows$inventory, c(388, 4.8, 300.8, 412.8))
  close_to(mixed_course$rounding$plan$total_cost, 60 * 800 + (706.4 + 400) * 10 + 13782 * 75)
  close_to(mixed_course$rounding$plan$total_cost, 1092714)
  # Only March selected: January and February keep 120 workers, which cannot cover February.
  fails(course_review("mixed", 3L), "cannot meet demand in P 2")
  cat("PASS course problems 13-15: level, chase netting rule and mixed plan with whole workers.\n")

  # The segment rule reproduces the separately written chase and level plans, closed periods included,
  # and every whole-worker level is the smallest that avoids a shortage given the stock carried in.
  set.seed(341)
  checked <- 0L
  for (case in 1:300) {
    n <- sample(2:7, 1)
    days <- sample(c(0, 0, 5:25), n, replace = TRUE)
    if (all(days == 0)) days[sample(n, 1)] <- 20
    demand <- round(runif(n, 0, 500), sample(0:2, 1))
    opening <- round(runif(1, 0, 300))
    k <- round(runif(1, 0.2, 3), 3)
    random <- settings(demand, days, workforce = sample(0:60, 1), opening = opening,
      ending = round(runif(1, 0, 200)), k = k)
    chase_raw <- tryCatch(ap_chase_plan(random), error = identity)
    if (!inherits(chase_raw, "error")) {
      close_to(ap_segment_plan(random, ap_segment_starts(random, "chase"))$workforce, chase_raw$workforce, 1e-9)
    }
    level_raw <- tryCatch(ap_level_plan(random), error = identity)
    if (!inherits(level_raw, "error")) {
      close_to(ap_segment_plan(random, 1L)$workforce, level_raw$workforce, 1e-9)
    }
    starts <- sort(sample(n, sample(1:n, 1)))
    whole <- tryCatch(ap_segment_plan(random, starts, whole = TRUE), error = identity)
    if (inherits(whole, "error")) next
    capacity <- k * days
    stock <- random$starting_inventory + cumsum(whole$regular) - cumsum(demand)
    stock[n] <- stock[n] - random$ending_inventory
    fixed <- seq_len(starts[1] - 1L)
    stopifnot(all(whole$workforce[fixed] == random$starting_workforce))
    tolerance <- 1e-9 * max(1, sum(demand), opening)
    if (any(stock[fixed] < -tolerance)) next  # the starting workforce alone may already run short
    stopifnot(all(stock >= -tolerance))
    ends <- c(starts[-1] - 1L, n)
    for (segment in seq_along(starts)) {
      span <- starts[segment]:ends[segment]
      level <- whole$workforce[span[1]]
      stopifnot(all(whole$workforce[span] == level), level == round(level), level >= 0)
      if (level == 0 || all(capacity[span] == 0)) next
      before <- if (span[1] == 1L) random$starting_inventory else random$starting_inventory +
        sum(whole$regular[seq_len(span[1] - 1L)]) - sum(demand[seq_len(span[1] - 1L)])
      one_less <- before + cumsum((level - 1) * capacity[span]) - cumsum(demand[span])
      if (span[length(span)] == n) one_less[length(span)] <- one_less[length(span)] - random$ending_inventory
      stopifnot(any(one_less < -tolerance))
      checked <- checked + 1L
    }
  }
  stopifnot(checked > 300L)
  cat("PASS segment rule matches the chase and level plans; whole-worker levels are minimal and feasible.\n")

  # A payroll entered per worker per day is divided by K; problem 13 then costs 1,086,790 as in the course.
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("Month,Demand,Working days", "Jan,1200,20", "Feb,1800,22", "Mar,1000,18", "Apr,1400,21"), path)
  shiny::testServer(aggregate_planning_server, {
    session$setInputs(source = "file", file = list(datapath = path, name = "course.csv"), separator = "auto",
      decimal = "auto", period_column = "Month", demand_column = "Demand", days_column = "Working days",
      demand_unit = "units", planning_unit = "units", days_unit = "days", currency = "USD",
      starting_workforce = 120, starting_inventory = 300, ending_inventory = 400, ending_mode = "minimum",
      productivity_mode = "manual", productivity = 0.4, hiring = 800, firing = 1200, holding = 10,
      regular = 75, overtime = 0, subcontract = 0, regular_basis = "unit")
    close_to(bundle()$costs[["regular"]], 75)
    stopifnot(identical(output$regular_note, ""))
    session$setInputs(regular_basis = "worker_day")
    close_to(bundle()$costs[["regular"]], 187.5)
    stopifnot(grepl("75 / K (0.4) = 187.5", output$regular_note, fixed = TRUE))
    level <- ap_run_review(list(settings = bundle(), method = "level", allow_overtime = FALSE, allow_idle = FALSE,
      allow_subcontract = FALSE, overtime_ratio = 0, overtime_limit = "0", subcontract_limit = "0", idle_cost = 0))
    close_to(level$rounding$plan$total_cost, 1086790)
    session$setInputs(productivity_mode = "historical", past_production = 400, past_workers = 50, past_days = 20)
    close_to(bundle()$costs[["regular"]], 187.5)
  })
  html <- htmltools::renderTags(aggregate_planning_ui("aggregate"))$html
  stopifnot(grepl("Per worker per day (payroll)", html, fixed = TRUE))
  cat("PASS payroll per worker-day converts with K, and the course level plan costs 1,086,790.\n")

  # Critical months and the search for mixed plans. Course example: critical months March and May, so the
  # workforce changes in periods 1, 4 and 6 (471,690 with whole workers); changes in 1, 5 and 8 cost 469,065.
  k <- 520 / (38 * 40)
  hybrid <- settings(c(420, 280, 460, 190, 310, 145, 110, 125), c(22, 16, 23, 20, 21, 22, 21, 22), workforce = 40, opening = 200,
    ending = 100, k = k, costs = c(800, 1250, 8.5, 75 / k, 0, 0))
  hybrid$regular_basis <- "worker_day"
  critical <- ap_critical_periods(hybrid)
  stopifnot(identical(critical$critical, c(3L, 5L)), identical(critical$starts, c(1L, 4L, 6L)))
  best <- ap_best_changes(hybrid, 3)
  stopifnot(identical(best$sets[[1L]], c(1L, 5L, 8L)), best$tried == 93L, !anyDuplicated(round(best$cost, 6)))
  close_to(round(best$cost[1L]), 469065)
  fails(ap_best_changes(settings(rep(10, 30), k = 1), 6), "too many combinations")
  table <- ap_compare_plans(list(settings = hybrid, overtime_ratio_box = 1, overtime_box = "1000", subcontract_box = "0"))
  value <- function(plan, column) table[[column]][table$Plan == plan]
  heuristics <- table$Plan[!table$Plan %in% c("Linear programming", "Transportation, minimum cost")]
  stopifnot(heuristics[1L] == "Mixed, best periods", !is.unsorted(table$Whole))
  close_to(round(value("Mixed, critical months", "Whole")), 471690)
  # Fair comparison: with a payroll, the transportation plan also pays its idle workers.
  plain <- ap_run_review(list(settings = hybrid, method = "transport_optimal", change_periods = NULL, allow_overtime = TRUE,
    allow_idle = FALSE, allow_subcontract = TRUE, overtime_ratio = 1, overtime_limit = "1000", subcontract_limit = "0", idle_cost = 0))$plan
  close_to(value("Transportation, minimum cost", "Whole"), plain$total_cost + sum(plain$rows$idle) * 75 / k)
  # Linear programming gets the same overtime, subcontracting and idle time, so it never costs more than transportation.
  stopifnot(value("Linear programming", "Original") <= value("Transportation, minimum cost", "Original") + 1e-6)
  open <- settings(c(1280, 640, 900, 1200, 2000, 1400), c(20, 24, 18, 26, 22, 15), workforce = 300, opening = 500, ending = 600,
    k = 0.14653, costs = c(500, 1000, 80, 120, 60, 200))
  open$regular_basis <- "unit"
  shared <- ap_compare_plans(list(settings = open, overtime_ratio_box = 1, overtime_box = "300", subcontract_box = "500"))
  # Reference costs from an independent solver (SciPy linprog).
  stopifnot(shared$Plan[1L] == "Linear programming",
    abs(shared$Original[shared$Plan == "Linear programming"] - 1145781.64) < 0.01,
    abs(shared$Original[shared$Plan == "Transportation, minimum cost"] - 1240336.46) < 0.01)
  # The step 3 plan and Compare plans show the same linear programming cost. The textbook total has no idle time.
  example <- ap_example()
  densepack <- settings(example$periods$Demand, example$periods$Working_days, workforce = 300, opening = 500, ending = 600,
    k = 0.14653, costs = unname(example$values[c("hiring", "firing", "holding", "regular", "overtime", "subcontract")]))
  densepack$regular_basis <- "unit"
  step3 <- list(allow_overtime = FALSE, allow_idle = FALSE, allow_subcontract = FALSE, idle_cost = 0)
  both <- ap_compare_plans(list(settings = densepack, overtime_ratio_box = 1, overtime_box = "0", subcontract_box = "0", lp_step3 = step3))
  stopifnot(abs(both$Original[both$Plan == "Linear programming"] - 379291.92) < 0.01,
    "Linear programming, idle time allowed" %in% both$Plan,
    abs(both$Whole[both$Plan == "Level"] - 580340) < 1)
  cat("PASS critical months, best periods and the plan comparison match the course example.\n")

  # A forecast with several periods becomes the planning table.
  offer <- shiny::reactiveVal(NULL)
  shiny::testServer(aggregate_planning_server, args = list(forecast_offer = offer), {
    session$setInputs(source = "forecast", planning_unit = "units")
    offer(list(period = c("49", "50", "51"), demand = c(10, 20, 30), series = "Demand", method = "Holt's Method", revision = 1L))
    session$flushReact()
    fails(periods(), "Enter the working days")
    session$setInputs(forecast_days = 20)
    session$setInputs(forecast_table_cell_edit = list(row = 2L, col = 2L, value = "18"))
    stopifnot(identical(periods()$demand, c(10, 20, 30)), identical(periods()$days, c(20, 18, 20)))
  })
  cat("PASS several forecast periods reach the planning table with editable working days.\n")
  # Every planning method gives a plan for the example of Aggregate Planning.
  example <- ap_example()
  values <- example$values
  bundle <- list(periods = data.frame(period = example$periods$Period, demand = example$periods$Demand, days = example$periods$Working_days),
    starting_workforce = values[["starting_workforce"]], starting_inventory = values[["starting_inventory"]], ending_inventory = values[["ending_inventory"]],
    ending_mode = "minimum", k = values[["productivity"]], costs = as.list(values[c("hiring", "firing", "holding", "regular", "overtime", "subcontract")]),
    regular_basis = "unit", unit = "units", currency = "USD")
  bundle$costs <- unlist(bundle$costs)
  for (method in unlist(ap_method_choices, use.names = FALSE)) {
    value <- ap_run_review(list(settings = bundle, method = method, change_periods = ap_critical_periods(bundle)$starts, allow_overtime = TRUE,
      allow_idle = FALSE, allow_subcontract = TRUE, overtime_ratio = 1, overtime_limit = example$limits[["overtime_limit"]],
      subcontract_limit = example$limits[["subcontract_limit"]], idle_cost = 0, families = example$families))
    stopifnot(is.finite(value$plan$total_cost), !is.null(value$disaggregation))
  }
  cat("PASS every planning method and the disaggregation solve the example.\n")
  # Workbooks of the Excel test of January 2027 (finding B04): an unfinished last period stays, with or without an empty Note column.
  for (name in c("planBad", "planNote")) shiny::testServer(aggregate_planning_server, {
    file <- file.path(app, "tests", "fixtures", "excel_findings", paste0(name, ".xlsx"))
    session$setInputs(source = "file", demand_unit = "units", planning_unit = "units", days_unit = "days", separator = "auto", decimal = "auto",
      file = data.frame(name = basename(file), size = 1, type = "", datapath = file), worksheet = "Data",
      period_column = "Period", demand_column = "Demand", days_column = "Days")
    fails(periods(), "Demand must be finite and non-negative at rows: 4")
    stopifnot(!grepl("periods are ready", output$demand_status$html))
    session$setInputs(edit_table_cell_edit = list(row = 4L, col = 1L, value = "130"))
    fails(periods(), "Working time must be finite and non-negative at rows: 4")
    session$setInputs(edit_table_cell_edit = list(row = 4L, col = 2L, value = "20"))
    stopifnot(identical(periods()$period, c("Jan", "Feb", "Mar", "Apr")), sum(periods()$demand) == 505)
  })
  cat("PASS B04 an unfinished last period blocks the plan until it is completed.\n")
})
