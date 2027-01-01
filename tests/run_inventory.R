# Assignment 5 numerical checks. Expected values come from the hand-worked
# examples in the project notes and from independent brute-force or simulation
# checks written here, not from the functions being tested.
local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  app <- if (is.na(script)) getwd() else dirname(dirname(normalizePath(script)))
  for (file in list.files(file.path(app, "R"), pattern = "[.]R$", full.names = TRUE))
    sys.source(file, envir = environment())

  passed <- 0L; failed <- 0L
  check <- function(name, code) {
    ok <- tryCatch({ force(code); TRUE }, error = function(e) { cat("FAIL", name, "-", conditionMessage(e), "\n"); FALSE })
    if (ok) { passed <<- passed + 1L; cat("PASS", name, "\n") } else failed <<- failed + 1L
  }
  near <- function(x, y, tol = 1e-6) if (any(abs(x - y) > tol * pmax(1, abs(y)))) stop(sprintf("expected %s, got %s",
    paste(signif(y, 10), collapse = ", "), paste(signif(x, 10), collapse = ", ")))
  fails_with <- function(expr, pattern) {
    message <- tryCatch({ force(expr); "" }, error = conditionMessage)
    if (!grepl(pattern, message, ignore.case = TRUE)) stop("expected an error matching '", pattern, "', got '", message, "'")
  }

  check("Units: the same demand per day, week, month or year gives the same annual rate", {
    near(inv_rate_per_year(4, "day", 250), 1000)
    near(inv_rate_per_year(1000 / 52, "week"), 1000)
    near(inv_rate_per_year(1000 / 12, "month"), 1000)
    near(inv_duration_years(63.2, "day", 250), 0.2528)
    near(inv_duration_years(0.2528 * 52, "week"), 0.2528)
    base <- inv_eoq(1000, 10, 2, 10, 0.2528)
    for (u in c("day", "week", "month")) {
      r <- inv_eoq(inv_rate_per_year(inv_rate_per_year(1, "year") * 1000 / inv_periods_per_year(u, 250), u, 250), 10, 2, 10,
                   inv_duration_years(0.2528 * inv_periods_per_year(u, 250), u, 250))
      stopifnot(r$q == base$q, r$r == base$r, r$on_order == base$on_order)
    }
    fails_with(inv_periods_per_year("day", 0), "greater than zero")
  })

  check("Holding cost: h directly or I x c with the percentage converted once", {
    near(inv_holding("rate", rate_percent = 20, unit_cost = 10)$h, 2)
    near(inv_holding("direct", h = 2)$h, 2)
    fails_with(inv_holding("direct", h = -1), "cannot be negative")
    fails_with(inv_holding("direct", h = 0), "greater than zero")
    fails_with(inv_holding("rate", rate_percent = 20, unit_cost = NA), "unit cost")
  })

  check("ABC: unsorted input, $ volume, cumulative share, inclusive limits and changed limits", {
    r <- inv_abc(c("Z", "X", "Y"), c(5, 8, 3), c(1, 10, 5))
    stopifnot(identical(r$table$item, c("X", "Y", "Z")), identical(r$table$class, c("A", "B", "C")))
    near(r$table$annual_volume, c(80, 15, 5)); near(r$table$cumulative_percent, c(80, 95, 100))
    stopifnot(identical(inv_abc(c("Z", "X", "Y"), c(5, 8, 3), c(1, 10, 5), 95, 99)$table$class, c("A", "A", "C")))
    # Leading zeros stay, ties keep code order, a dominant item is still class A.
    t <- inv_abc(c("002", "001", "010"), c(1, 1, 98), c(1, 1, 1))
    stopifnot(identical(t$table$item, c("010", "001", "002")), t$table$class[1] == "A", length(t$warnings) == 1)
    fails_with(inv_abc("X", 0, 5), "zero")
    fails_with(inv_abc(c("X", "Y"), c(1, -2), c(1, 1)), "negative.*row 2")
    fails_with(inv_abc("X", 1, 1, 95, 80), "0 < A limit < B limit")
    stopifnot(length(inv_abc(c("X", "X"), c(1, 2), c(1, 1))$warnings) == 1)
  })

  check("EOQ: textbook example, rounding and costs agree with a numerical minimiser", {
    r <- inv_eoq(1000, 10, 2, 10, 0)
    stopifnot(r$q == 100, r$orders_per_year == 10)
    near(r$cycle_years * 250, 25); near(r$costs[["ordering"]], 100); near(r$costs[["holding"]], 100)
    near(r$costs[["relevant"]], 200); near(r$costs[["total"]], 10200)
    # Independent: the continuous minimiser of DS/Q + hQ/2.
    near(stats::optimize(function(q) 1000 * 10 / q + q, c(1, 1000), tol = 1e-10)$minimum, r$q_star, 1e-5)
    r <- inv_eoq(1000, 9.9, 2, 10, 0)
    near(r$q_star, 99.498744, 1e-8); stopifnot(r$q == 100)
    near(r$optimal_costs[["relevant"]], 198.997487, 1e-8); near(r$costs[["relevant"]], 199)
    stopifnot(inv_eoq(800, 25, 4, NA, 0)$q == 100) # sqrt(10000) is exactly 100: no spurious 101
  })

  check("Reorder point when the lead time exceeds the cycle: R 253, two orders on the way, 53 on hand", {
    r <- inv_eoq(1000, 10, 2, 10, 63.2 / 250)
    near(r$r_raw, 252.8); stopifnot(r$r == 253, r$on_order == 2, r$on_hand_trigger == 53, r$lead_exceeds_cycle)
    # Independent event simulation: place an order whenever the position reaches R.
    simulate <- function(D, Q, L, R, horizon = 3) {
      t <- 0; on_hand <- Q + (R - D * L); pipeline <- numeric(); dt <- 1e-5; seen <- c()
      while (t < horizon) {
        t <- t + dt; on_hand <- on_hand - D * dt
        arrived <- pipeline <= t + 1e-12
        on_hand <- on_hand + Q * sum(arrived); pipeline <- pipeline[!arrived]
        if (on_hand + Q * length(pipeline) <= R + 1e-9) {
          if (t > 1) seen <- rbind(seen, c(length(pipeline), on_hand))
          pipeline <- c(pipeline, t + L)
        }
      }
      seen
    }
    events <- simulate(1000, 100, 0.2528, 253)
    stopifnot(all(events[, 1] == 2)); near(events[, 2], rep(53, nrow(events)), 1e-2)
    # Exact multiple: L = T. The delivery arrives first, so no order is outstanding.
    stopifnot(inv_eoq(1000, 10, 2, 10, 0.1)$on_order == 0, inv_eoq(1000, 10, 2, 10, 0.1)$on_hand_trigger == 100)
    stopifnot(inv_eoq(1000, 10, 2, 10, 0)$r == 0)
    path <- inv_eoq_path(r)
    pos <- path[path$series != "On-hand stock", ]
    stopifnot(min(pos$level) >= 253 - 1e-9, max(pos$level) <= 353 + 1e-9)
    stopifnot(min(path$level[path$series == "On-hand stock"]) >= 0)
  })

  check("EPQ: lot 142, Imax 71, uptime = downtime = 17.75 days; P <= lambda rejected", {
    r <- inv_epq(1000, 2000, 10, 2)
    near(r$q_star, 141.421356, 1e-8); stopifnot(r$q == 142); near(r$max_inventory, 71)
    near(r$uptime_years * 250, 17.75); near(r$downtime_years * 250, 17.75); near(r$cycle_years * 250, 35.5)
    near(r$costs[["relevant"]], 141.422535, 1e-8)
    # Independent: average inventory from the area under the sawtooth path.
    p <- inv_epq_path(r, cycles = 1)
    area <- sum(diff(p$time) * (head(p$level, -1) + tail(p$level, -1)) / 2)
    near(2 * area / r$cycle_years, r$max_inventory, 1e-9)
    near(r$costs[["holding"]], 2 * area / r$cycle_years)
    fails_with(inv_epq(1000, 1000, 10, 2), "P <= lambda")
    fails_with(inv_epq(1000, 900, 10, 2), "P <= lambda")
  })

  check("All-units discount: break quantity 150 wins and matches a brute-force search over every Q", {
    breaks <- data.frame(min_qty = c(1, 150, 500), unit_price = c(10, 9.9, 9.8))
    r <- inv_discount(1000, 10, breaks, "rate", rate_percent = 20)
    near(r$table$eoq, c(100, 100.503782, 101.015254), 1e-8)
    stopifnot(identical(r$table$realizable, c(TRUE, FALSE, FALSE)), identical(r$table$candidate, c(100, 150, 500)))
    near(r$table$total, c(10200, 10115.166667, 10310), 1e-8)
    stopifnot(r$q == 150, r$price == 9.9)
    q <- 1:3000
    price <- ifelse(q >= 500, 9.8, ifelse(q >= 150, 9.9, 10))
    brute <- 1000 * price + 1000 * 10 / q + 0.2 * price * q / 2
    stopifnot(q[which.min(brute)] == r$q); near(min(brute), r$total)
    # EOQ above its range is capped at the last quantity of that range, never priced lower.
    capped <- inv_discount(1000, 10, data.frame(min_qty = c(0, 50), unit_price = c(10, 9)), "direct", holding = 2)
    stopifnot(capped$table$candidate[1] == 49, grepl("above", capped$table$status[1]), capped$q == 100)
    # A rounded EOQ that reaches the next price break is not realizable at the lower-quantity price (EOQ 499.5, break 500).
    edge <- inv_discount(499.5^2 / 20, 10, data.frame(min_qty = c(0, 500), unit_price = c(10, 9)), "direct", holding = 1)
    stopifnot(identical(edge$table$realizable, c(FALSE, TRUE)), identical(edge$table$candidate, c(499, 500)))
    fails_with(inv_discount(1000, 10, data.frame(min_qty = c(1, 150, 100), unit_price = c(10, 9.9, 9.8)), "rate", rate_percent = 20),
      "not in increasing order: row 3")
    fails_with(inv_discount(1000, 10, data.frame(min_qty = c(1, 150, 150), unit_price = c(10, 9.9, 9.8)), "rate", rate_percent = 20),
      "row 3")
    fails_with(inv_discount(1000, 10, data.frame(min_qty = c(1, NA), unit_price = c(10, 9)), "rate", rate_percent = 20), "row 2")
  })

  check("Newsvendor normal: c_o 4, c_u 12, CR 0.75, Q* 113.49 -> 114, order 94, expected cost 101.7214", {
    n <- inv_newsvendor(10, 16, 6, 6, 20, list(type = "normal", mean = 100, sd = 20))
    near(c(n$overage, n$underage, n$critical_ratio), c(4, 12, 0.75))
    near(n$q_star, 113.489795, 1e-8); stopifnot(n$target == 114, n$order == 94)
    near(n$expected_loss, 101.721401, 1e-8)
    # Independent: numerical integration of the expected mismatch cost.
    f <- function(x) (4 * pmax(114 - x, 0) + 12 * pmax(x - 114, 0)) * stats::dnorm(x, 100, 20)
    near(stats::integrate(f, -Inf, Inf, rel.tol = 1e-10)$value, n$expected_loss, 1e-6)
    u <- inv_newsvendor(10, 16, 6, 6, 120, list(type = "normal", mean = 100, sd = 20))
    stopifnot(u$order == 0, u$stock == 120)
    fails_with(inv_newsvendor(10, 16, 12, 0, 0, list(type = "normal", mean = 100, sd = 20)), "c - v must be positive")
  })

  check("Newsvendor discrete: penalty 6 -> target 150, order 130, cost 180; penalty 0 -> 100, 80, 130", {
    t <- data.frame(demand = c(100, 50, 150), probability = c(0.5, 0.2, 0.3))
    a <- inv_newsvendor(10, 16, 6, 6, 20, list(type = "discrete", table = t))
    near(a$table$cumulative, c(0.2, 0.7, 1)); stopifnot(a$target == 150, a$order == 130); near(a$expected_loss, 180)
    b <- inv_newsvendor(10, 16, 6, 0, 20, list(type = "discrete", table = t))
    near(b$critical_ratio, 0.6); stopifnot(b$target == 100, b$order == 80); near(b$expected_loss, 130)
    # Independent: brute-force expected cost over every whole stock level.
    cost <- function(y, cu) sum(t$probability * (4 * pmax(y - t$demand, 0) + cu * pmax(t$demand - y, 0)))
    stopifnot(which.min(sapply(0:200, cost, cu = 12)) - 1 == 150, which.min(sapply(0:200, cost, cu = 6)) - 1 == 100)
    # Equal cumulative and CR picks that value; duplicates merge.
    e <- inv_newsvendor(10, 16, 6, 0, 0, list(type = "discrete", table = data.frame(demand = c(10, 20, 10), probability = c(0.3, 0.4, 0.3))))
    stopifnot(nrow(e$table) == 2, e$target == 10)
    fails_with(inv_newsvendor(10, 16, 6, 0, 0, list(type = "discrete", table = data.frame(demand = c(1, 2), probability = c(0.5, 0.6)))), "sum to 1")
    fails_with(inv_newsvendor(10, 16, 6, 0, 0, list(type = "discrete", table = data.frame(demand = c(1, 2), probability = c(-0.5, 1.5)))), "negative")
  })

  check("Item lists keep every row for UTF-8 and Turkish Excel (Windows-1254) CSV files", {
    path <- tempfile(fileext = ".csv"); on.exit(unlink(path), add = TRUE)
    rows <- c("Kod;A\u00e7\u0131klama;Talep;Birim maliyet", "007;Vida;100;2", "A2;\u00c7elik somun;50;3", "A3;\u015ei\u015fe;70;1", "A4;Conta;20;9")
    for (encoding in c("UTF-8", "CP1254")) {
      writeBin(iconv(paste(rows, collapse = "\r\n"), "UTF-8", encoding, toRaw = TRUE)[[1]], path)
      data <- inv_read_items(path, "items.csv")
      stopifnot(nrow(data) == 4, identical(names(data)[2], "A\u00e7\u0131klama"), identical(data[[2]][3], "\u015ei\u015fe"),
        identical(data$Kod[1], "007"))
      items <- inv_items_table(data, list(code = "Kod", demand = "Talep", unit_cost = "Birim maliyet", order_cost = "",
        holding = "", production = "", lead_time = ""))
      near(items$demand, c(100, 50, 70, 20))
    }
    writeLines(c("Item,Demand,Cost", "A,1,2", "B,\"3,4"), path)
    fails_with(inv_read_items(path, "items.csv"), "same number of columns in every row")
  })

  check("Long item lists: every bad row is counted, tables are paged and the Pareto chart keeps its two scales", {
    fails_with(inv_abc(c("A", "B", "C", "D"), c(5, -1, -2, 3), c(1, 1, 1, 1)), "row 2, item B\\). The same applies to 1 more row\\.")
    fails_with(inv_abc(c("A", "B", "C"), c(5, NA, NA), c(1, 1, 1)), "row 2 \\(item B\\)\\. The same applies to 1 more row\\.")
    repeated <- inv_abc(rep(sprintf("I%02d", 1:8), 2), rep(1:8, 2), rep(1, 16))
    stopifnot(grepl("I01, I02, I03, I04, I05 and 3 more", repeated$warnings))
    set.seed(75)
    big <- inv_abc(sprintf("SKU%04d", 1:500), round(rexp(500, 1 / 400)) + 1, round(rexp(500, 1 / 8), 2) + 0.05)
    stopifnot(isTRUE(inv_datatable(big$table)$x$options$paging), inv_datatable(big$table)$x$options$pageLength == 25,
      isFALSE(inv_datatable(big$table[1:3, ])$x$options$paging))
    # Numeric columns are right-aligned through a plain array of column positions.
    targets <- inv_datatable(data.frame(Item = "A", Demand = 1, Cost = 2))$x$options$columnDefs[[1]]$targets
    stopifnot(is.null(names(targets)), identical(as.integer(targets), 1:2))
    for (result in list(big, inv_abc(c("X", "Y", "Z"), c(8, 3, 5), c(10, 5, 1)))) {
      built <- ggplot2::ggplot_build(inv_pareto_plot(result))
      bars <- built$data[[1]]; line <- built$data[[3]]
      top <- max(result$table$annual_volume)
      # Bars are drawn at each item's own volume; the cumulative line ends at 100 % of the bar axis height.
      near(max(bars$ymax), top); near(max(line$y), top); near(line$y[1], result$table$cumulative_percent[1] * top / 100)
      near(built$data[[2]]$yintercept, c(result$a_limit, result$b_limit) * top / 100)
    }
  })

  check("Invalid inputs give clear messages", {
    fails_with(inv_eoq(NA, 10, 2), "Demand: enter a number")
    fails_with(inv_eoq(-5, 10, 2), "Demand cannot be negative")
    fails_with(inv_eoq(1000, 0, 2), "greater than zero")
    fails_with(inv_eoq(1000, 10, 2, 10, -1), "Lead time cannot be negative")
  })

  check("B12 Discounts: the rounded-up choice stays, the cheapest whole quantity is shown beside it", {
    small <- inv_discount(100, 1, data.frame(min_qty = 1, unit_price = 1), "direct", 100)
    larger <- inv_discount(10, 11, data.frame(min_qty = 0, unit_price = 10), "direct", 200)
    near(c(small$q, small$total, small$whole_q), c(2, 250, 1)); near(small$whole_total, 250)
    near(c(larger$q, larger$total, larger$whole_q, larger$whole_total), c(2, 355, 1, 310))
    # discount.xlsx of the Excel test: the rounded-up Q = 2 costs 313, the whole quantity 1 costs 311.
    excel <- inv_discount(6, 1, data.frame(min_qty = c(1, 10), unit_price = c(50, 49)), "rate", rate_percent = 20)
    near(c(excel$q, excel$total, excel$table$total[2], excel$whole_q, excel$whole_total), c(2, 313, 343.6, 1, 311))
    set.seed(12)
    for (i in 1:60) {
      D <- sample(5:400, 1); S <- sample(1:40, 1); starts <- c(0, sort(sample(2:60, sample(0:3, 1))))
      offer <- data.frame(min_qty = starts, unit_price = sort(stats::runif(length(starts), 1, 20), decreasing = TRUE))
      r <- inv_discount(D, S, offer, "rate", rate_percent = sample(10:300, 1))
      q <- 1:2000; row <- findInterval(q, pmax(starts, 1))
      cost <- D * offer$unit_price[row] + D * S / q + r$table$holding[row] * q / 2
      near(r$whole_total, min(cost)); near(cost[r$whole_q], min(cost)); stopifnot(r$whole_total <= r$total + 1e-9)
    }
  })

  check("B11 Newsvendor: a probability sum within the tolerance always reaches the critical ratio", {
    table <- data.frame(demand = c(50, 100), probability = c(0.5, 0.4999999))
    r <- inv_newsvendor(10, 1e7, 6, 0, 20, list(type = "discrete", table = table))
    stopifnot(r$target == 100, r$order == 80, all(is.finite(c(r$expected_over, r$expected_short, r$expected_loss))))
    fails_with(inv_newsvendor(10, 1e7, 6, 0, 20, list(type = "discrete", table = data.frame(demand = c(50, 100), probability = c(0.5, 0.4)))), "sum")
  })

  check("B22 Rounding up: noise is removed, large and nearly whole values stay exact", {
    stopifnot(inv_ceiling(1e9) == 1e9, inv_ceiling(1e12) == 1e12, inv_ceiling(2^52) == 2^52, inv_ceiling(1e9 + 0.01) == 1e9 + 1,
      inv_ceiling(0) == 0, inv_ceiling(1e-4) == 1, inv_ceiling(0.1 * 3 * 10) == 3, inv_ceiling(100.0000000001) == 100,
      inv_ceiling(99.9999999999) == 100, inv_ceiling(100.001) == 101, inv_ceiling(99.5) == 100,
      identical(inv_ceiling(c(1.2, 2, 1e9)), c(2, 3 - 1, 1e9)))
    table <- data.frame(demand = c(5e8, 1e9), probability = c(0.5, 0.5))
    r <- inv_newsvendor(10, 20, 6, 0, 0, list(type = "discrete", table = table))
    stopifnot(r$target == 1e9, r$order == 1e9, r$expected_short == 0)
    stopifnot(inv_epq(1e9, 2e9, 50, 1, 10)$q %% 1 == 0, inv_discount(1e9, 1e9 / 2, data.frame(min_qty = 1, unit_price = 1), "direct", 1)$q == 1e9)
  })

  cat(sprintf("\nInventory checks: %d passed; %d failed.\n", passed, failed))
  if (failed) quit(status = 1)
})
