# Inventory planning calculations (Assignment 5).
# Every function takes plain values, checks them and returns a list. The Shiny
# module only formats these results, so the numbers can be tested without a UI.
# Time base: all rates are converted to years before any calculation.

inv_stop <- function(...) stop(paste0(...), call. = FALSE)

inv_time_units <- c("Working day" = "day", "Week" = "week", "Month" = "month", "Year" = "year")

# Number of time units in one year. Working days come from the user's calendar.
inv_periods_per_year <- function(unit, working_days = 250) {
  if (identical(unit, "day")) {
    inv_value(working_days, "Working days per year", positive = TRUE)
    return(working_days)
  }
  switch(unit, week = 52, month = 12, year = 1, inv_stop("Select a time unit (day, week, month or year)."))
}

inv_unit_name <- function(unit, plural = TRUE) {
  names <- if (plural) c(day = "working days", week = "weeks", month = "months", year = "years")
           else c(day = "working day", week = "week", month = "month", year = "year")
  unname(names[[unit]])
}

# A rate per unit time (demand, production) expressed per year.
inv_rate_per_year <- function(value, unit, working_days = 250) value * inv_periods_per_year(unit, working_days)
# A duration (lead time) expressed in years, and back.
inv_duration_years <- function(value, unit, working_days = 250) value / inv_periods_per_year(unit, working_days)
inv_years_to_unit <- function(years, unit, working_days = 250) years * inv_periods_per_year(unit, working_days)

inv_value <- function(x, label, positive = FALSE, allow_zero = TRUE) {
  if (length(x) != 1L || is.null(x) || is.na(x) || !is.finite(as.numeric(x))) inv_stop(label, ": enter a number.")
  x <- as.numeric(x)
  if (x < 0) inv_stop(label, " cannot be negative.")
  if (positive && x == 0) inv_stop(label, " must be greater than zero.")
  if (!allow_zero && x == 0) inv_stop(label, " must be greater than zero.")
  x
}

# Round up to whole units without turning 100.0000000001 (floating-point noise) into 101. Only a value that
# differs from a whole number by noise is taken as that number. The allowance follows the precision of a double
# at this size and stays below one unit, so 1,000,000,000 is not lowered to 999,999,999.
inv_ceiling <- function(x) {
  noise <- pmin(0.25, pmax(pmin(1e-9 * pmax(1, abs(x)), 1e-6), 8 * .Machine$double.eps * abs(x)))
  ifelse(abs(x - round(x)) <= noise, round(x), ceiling(x))
}

# Holding cost per unit per year: entered directly (h) or as interest rate I (%) times unit cost c.
inv_holding <- function(mode, h = NA, rate_percent = NA, unit_cost = NA) {
  if (identical(mode, "direct")) {
    h <- inv_value(h, "Holding cost h", positive = TRUE)
    return(list(h = h, mode = "direct", text = sprintf("h = %s per unit per year", inv_fmt(h))))
  }
  if (!identical(mode, "rate")) inv_stop("Choose how the holding cost is entered.")
  rate <- inv_value(rate_percent, "Annual holding rate I", positive = TRUE)
  cost <- inv_value(unit_cost, "Unit cost c (needed for I x c)", positive = TRUE)
  h <- rate / 100 * cost
  list(h = h, mode = "rate", rate = rate / 100,
       text = sprintf("h = I x c = %s%% x %s = %s per unit per year", inv_fmt(rate), inv_fmt(cost), inv_fmt(h)))
}

inv_fmt <- function(x, digits = 6) {
  vapply(x, function(v) if (is.na(v)) "-" else if (!is.finite(v)) as.character(v) else
    format(round(v, digits), digits = 15, big.mark = ",", scientific = FALSE, trim = TRUE, drop0trailing = TRUE),
    character(1), USE.NAMES = FALSE)
}

# ---------------------------------------------------------------- ABC analysis

inv_abc <- function(code, annual_demand, unit_cost, a_limit = 80, b_limit = 95) {
  code <- trimws(as.character(code))
  n <- length(code)
  if (!n) inv_stop("The item list is empty.")
  if (length(annual_demand) != n || length(unit_cost) != n) inv_stop("Each item needs a demand and a unit cost.")
  if (any(is.na(code) | !nzchar(code))) inv_stop("Item codes cannot be empty (row ", which(is.na(code) | !nzchar(code))[1], ").")
  check_column <- function(x, label) {
    x <- suppressWarnings(as.numeric(x))
    others <- function(rows) if (length(rows) > 1L) sprintf(" The same applies to %d more row%s.", length(rows) - 1L,
      if (length(rows) == 2L) "" else "s") else ""
    bad <- which(is.na(x) | !is.finite(x))
    if (length(bad)) inv_stop(label, " is missing or not a number in row ", bad[1], " (item ", code[bad[1]], ").", others(bad))
    neg <- which(x < 0)
    if (length(neg)) inv_stop(label, " cannot be negative (row ", neg[1], ", item ", code[neg[1]], ").", others(neg))
    x
  }
  annual_demand <- check_column(annual_demand, "Annual demand")
  unit_cost <- check_column(unit_cost, "Unit cost")
  a_limit <- inv_value(a_limit, "Class A limit")
  b_limit <- inv_value(b_limit, "Class B limit")
  if (!(a_limit > 0 && a_limit < b_limit && b_limit <= 100)) {
    inv_stop("Class limits must satisfy 0 < A limit < B limit <= 100%.")
  }
  volume <- annual_demand * unit_cost
  total <- sum(volume)
  if (total <= 0) inv_stop("The total annual $ volume is zero, so the items cannot be classified.")
  # Highest $ volume first; equal volumes keep a stable order by item code.
  order_index <- order(-volume, code, seq_len(n))
  share <- volume[order_index] / total * 100
  cumulative <- cumsum(share)
  tol <- 1e-9
  class <- ifelse(cumulative <= a_limit + tol, "A", ifelse(cumulative <= b_limit + tol, "B", "C"))
  # The top item is always A, even when it alone exceeds the A limit.
  first_note <- if (class[1] != "A") {
    class[1] <- "A"
    sprintf("Item %s alone exceeds the %s%% A limit and is placed in class A.", code[order_index[1]], inv_fmt(a_limit))
  } else NULL
  table <- data.frame(rank = seq_len(n), item = code[order_index], annual_demand = annual_demand[order_index],
    unit_cost = unit_cost[order_index], annual_volume = volume[order_index], share_percent = share,
    cumulative_percent = cumulative, class = class, stringsAsFactors = FALSE)
  counts <- table(factor(class, levels = c("A", "B", "C")))
  shares <- tapply(share, factor(class, levels = c("A", "B", "C")), sum)
  shares[is.na(shares)] <- 0
  duplicates <- unique(code[duplicated(code)])
  warnings <- c(first_note, if (length(duplicates)) sprintf("Repeated item code(s): %s%s. Each row is classified separately; check the file.",
    paste(utils::head(duplicates, 5L), collapse = ", "),
    if (length(duplicates) > 5L) sprintf(" and %d more", length(duplicates) - 5L) else ""))
  a_items <- table$item[table$class == "A"]
  shown <- paste(utils::head(a_items, 5), collapse = ", ")
  if (length(a_items) > 5) shown <- paste0(shown, ", ...")
  summary <- if (length(a_items) == 1) {
    sprintf("Prioritize item %s (class A): it accounts for %s%% of the annual $ volume.", shown, inv_fmt(shares[["A"]], 2))
  } else {
    sprintf("Prioritize the %d class A items (%s): together they account for %s%% of the annual $ volume.",
      length(a_items), shown, inv_fmt(shares[["A"]], 2))
  }
  list(table = table, total_volume = total, a_limit = a_limit, b_limit = b_limit,
       class_counts = as.integer(counts), class_shares = as.numeric(shares), warnings = warnings, summary = summary)
}

# ---------------------------------------------------------------- EOQ and reorder point

inv_eoq <- function(demand, order_cost, holding, unit_cost = NA, lead_time_years = 0) {
  D <- inv_value(demand, "Demand", positive = TRUE)
  S <- inv_value(order_cost, "Ordering cost S", positive = TRUE)
  h <- inv_value(holding, "Holding cost h", positive = TRUE)
  L <- inv_value(lead_time_years, "Lead time")
  c <- if (is.null(unit_cost) || is.na(unit_cost)) NA_real_ else inv_value(unit_cost, "Unit cost")
  q_star <- sqrt(2 * D * S / h)
  q <- max(1, inv_ceiling(q_star))
  costs <- function(Q) {
    ordering <- D * S / Q
    holding_cost <- h * Q / 2
    c(ordering = ordering, holding = holding_cost, relevant = ordering + holding_cost,
      purchase = D * c, total = D * c + ordering + holding_cost)
  }
  r_raw <- D * L
  r <- inv_ceiling(r_raw)
  cycle <- q / D
  # Orders still outstanding when a new one is placed. A delivery due at the
  # same instant is received first, so an exact multiple counts one fewer.
  on_order <- if (L > 0) max(0, inv_ceiling(r_raw / q) - 1) else 0
  list(method = "eoq", demand = D, order_cost = S, holding = h, unit_cost = c, lead_time_years = L,
       q_star = q_star, q = q, orders_per_year = D / q, cycle_years = cycle,
       costs = costs(q), optimal_costs = costs(q_star),
       r_raw = r_raw, r = r, on_order = on_order, on_hand_trigger = r - on_order * q,
       lead_exceeds_cycle = L > cycle)
}

# On-hand and inventory-position paths for the rounded EOQ policy (steady state).
# Orders arrive at 0, T, 2T, ... and are placed a lead time earlier, when the
# inventory position falls to R. Consecutive points with equal times draw the jumps.
inv_eoq_path <- function(result, cycles = 3) {
  D <- result$demand; Q <- result$q; T <- result$cycle_years; L <- result$lead_time_years
  R <- result$r
  residual <- R - D * L # on-hand stock left when an order arrives (rounding buffer)
  horizon <- cycles * T
  k <- seq_len(cycles) - 1
  on_hand <- data.frame(time = c(rbind(k * T, (k + 1) * T)), level = rep(c(residual + Q, residual), cycles))
  phase <- (-L) %% T
  if (T - phase < 1e-12 * T) phase <- 0
  orders <- phase + (0:(cycles + 1)) * T
  orders <- orders[orders > 1e-12 * T & orders < horizon - 1e-12 * T]
  last_before <- if (phase == 0) 0 else phase - T
  start <- R + Q - D * (0 - last_before)
  last <- if (length(orders)) max(orders) else last_before
  position <- data.frame(time = c(0, rep(orders, each = 2), horizon),
    level = c(start, rep(c(R, R + Q), length(orders)), R + Q - D * (horizon - last)))
  rbind(cbind(on_hand, series = "On-hand stock"),
        cbind(position, series = "Inventory position (on hand + on order)"))
}

# ---------------------------------------------------------------- EPQ

inv_epq <- function(demand, production, setup_cost, holding, unit_cost = NA) {
  D <- inv_value(demand, "Demand", positive = TRUE)
  P <- inv_value(production, "Production rate P", positive = TRUE)
  S <- inv_value(setup_cost, "Setup cost S", positive = TRUE)
  h <- inv_value(holding, "Holding cost h", positive = TRUE)
  c <- if (is.null(unit_cost) || is.na(unit_cost)) NA_real_ else inv_value(unit_cost, "Unit cost")
  if (P <= D) {
    inv_stop(sprintf(paste("The production rate must exceed the demand rate (P <= lambda: P = %s, lambda = %s units per year).",
      "With P <= lambda the plant never builds stock, so no lot size exists."), inv_fmt(P), inv_fmt(D)))
  }
  f <- 1 - D / P
  q_star <- sqrt(2 * D * S / (h * f))
  q <- max(1, inv_ceiling(q_star))
  costs <- function(Q) {
    setup <- D * S / Q
    holding_cost <- h * Q * f / 2
    c(setup = setup, holding = holding_cost, relevant = setup + holding_cost,
      purchase = D * c, total = D * c + setup + holding_cost)
  }
  list(method = "epq", demand = D, production = P, setup_cost = S, holding = h, unit_cost = c,
       factor = f, q_star = q_star, q = q, uptime_years = q / P, cycle_years = q / D,
       downtime_years = q / D - q / P, max_inventory = q * f, runs_per_year = D / q,
       costs = costs(q), optimal_costs = costs(q_star))
}

inv_epq_path <- function(result, cycles = 3) {
  T <- result$cycle_years; up <- result$uptime_years
  starts <- (seq_len(cycles) - 1) * T
  data.frame(time = c(rbind(starts, starts + up), cycles * T),
             level = c(rep(c(0, result$max_inventory), cycles), 0),
             series = "On-hand stock")
}

# ---------------------------------------------------------------- All-units discount

inv_discount <- function(demand, order_cost, breaks, holding_mode, holding = NA, rate_percent = NA) {
  D <- inv_value(demand, "Demand", positive = TRUE)
  S <- inv_value(order_cost, "Ordering cost S", positive = TRUE)
  if (!is.data.frame(breaks) || !nrow(breaks)) inv_stop("Enter at least one price break.")
  min_qty <- suppressWarnings(as.numeric(breaks$min_qty))
  price <- suppressWarnings(as.numeric(breaks$unit_price))
  for (i in seq_along(min_qty)) {
    if (is.na(min_qty[i]) || !is.finite(min_qty[i])) inv_stop("Price breaks: enter a minimum quantity in row ", i, ".")
    if (is.na(price[i]) || !is.finite(price[i])) inv_stop("Price breaks: enter a unit price in row ", i, ".")
    if (min_qty[i] < 0) inv_stop("Price breaks: the minimum quantity in row ", i, " cannot be negative.")
    if (min_qty[i] != round(min_qty[i])) inv_stop("Price breaks: the minimum quantity in row ", i, " must be a whole number of units.")
    if (price[i] <= 0) inv_stop("Price breaks: the unit price in row ", i, " must be greater than zero.")
    if (i > 1 && min_qty[i] <= min_qty[i - 1]) {
      inv_stop(sprintf("Price breaks are not in increasing order: row %d (%s) must have a larger minimum quantity than row %d (%s).",
        i, inv_fmt(min_qty[i]), i - 1, inv_fmt(min_qty[i - 1])))
    }
  }
  lower <- pmax(min_qty, 1)
  upper <- c(min_qty[-1] - 1, Inf)
  empty <- which(lower > upper)
  if (length(empty)) inv_stop("Price breaks: row ", empty[1], " contains no whole order quantity.")
  if (identical(holding_mode, "direct")) {
    h <- rep(inv_value(holding, "Holding cost h", positive = TRUE), length(price))
  } else if (identical(holding_mode, "rate")) {
    h <- inv_value(rate_percent, "Annual holding rate I", positive = TRUE) / 100 * price
  } else inv_stop("Choose how the holding cost is entered.")
  eoq <- sqrt(2 * D * S / h)
  # An order is a whole number of units, so the rounded EOQ is the one compared with the price range.
  raw_candidate <- pmax(1, inv_ceiling(eoq))
  realizable <- raw_candidate >= lower & raw_candidate <= upper
  candidate <- pmin(pmax(raw_candidate, lower), upper)
  status <- ifelse(raw_candidate < lower, "EOQ below range: order the break quantity",
            ifelse(raw_candidate > upper, "EOQ above range: largest quantity at this price", "EOQ realizable"))
  purchase <- D * price
  ordering <- D * S / candidate
  holding_cost <- h * candidate / 2
  total <- purchase + ordering + holding_cost
  # Lowest total cost; ties go to the smaller order quantity. The purchase cost can be a billion times the saving, so
  # costs are compared by their difference: D x (price difference) plus the difference of ordering and holding cost.
  # Two costs are equal only when they differ by no more than the rounding error of this subtraction.
  relevant <- function(Q, row) D * S / Q + h[row] * Q / 2
  gap <- function(Q, row, Q0, row0) D * (price[row] - price[row0]) + (relevant(Q, row) - relevant(Q0, row0))
  noise <- function(Q, row, Q0, row0) 8 * .Machine$double.eps *
    (ifelse(price[row] == price[row0], 0, D * (price[row] + price[row0])) + relevant(Q, row) + relevant(Q0, row0))
  cheapest <- function(Q, row) {
    first <- which.min(gap(Q, row, Q[1L], row[1L]))
    first <- which.min(gap(Q, row, Q[first], row[first]))
    ties <- which(gap(Q, row, Q[first], row[first]) <= noise(Q, row, Q[first], row[first]))
    list(at = ties[which.min(Q[ties])], tie = length(ties) > 1L)
  }
  main <- cheapest(candidate, seq_along(price))
  best <- main$at
  table <- data.frame(row = seq_along(price), min_qty = min_qty,
    max_qty = ifelse(is.finite(upper), upper, NA_real_), unit_price = price, holding = h,
    eoq = eoq, realizable = realizable, candidate = candidate, status = status,
    purchase = purchase, ordering = ordering, holding_cost = holding_cost, total = total,
    best = seq_along(price) == best, stringsAsFactors = FALSE)
  # Comparison only: the cheapest whole quantity. The cost is convex, so in every price range it is one of the two
  # whole neighbours of the EOQ, moved into the range.
  whole <- cbind(pmin(pmax(floor(eoq), lower), upper), pmin(pmax(ceiling(eoq), lower), upper))
  whole_row <- rep(seq_along(price), 2L)
  exact <- cheapest(c(whole), whole_row)$at
  whole_q <- c(whole)[exact]; whole_row <- whole_row[exact]
  saving <- -gap(whole_q, whole_row, candidate[best], best)
  list(method = "discount", whole_q = whole_q, whole_price = price[whole_row], whole_total = purchase[whole_row] + relevant(whole_q, whole_row),
       # What the cheapest whole quantity saves against the selected one, 0 when the two cost the same.
       whole_saving = if (saving > noise(whole_q, whole_row, candidate[best], best)) saving else 0,
       demand = D, order_cost = S, table = table, best = best, q = candidate[best], price = price[best], total = total[best], tie = main$tie)
}

inv_discount_curves <- function(result, points = 200) {
  t <- result$table
  right <- max(c(t$candidate, t$min_qty, t$eoq)) * 1.25
  q <- unique(sort(c(seq(1, right, length.out = points), t$candidate, t$min_qty[t$min_qty >= 1])))
  rows <- lapply(seq_len(nrow(t)), function(i) {
    total <- result$demand * t$unit_price[i] + result$demand * result$order_cost / q + t$holding[i] * q / 2
    upper <- if (is.na(t$max_qty[i])) Inf else t$max_qty[i]
    data.frame(q = q, total = total, price = sprintf("%s per unit", inv_fmt(t$unit_price[i])),
               valid = q >= max(1, t$min_qty[i]) & q <= upper, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# ---------------------------------------------------------------- Newsvendor

inv_newsvendor_table <- function(demand, probability) {
  demand <- suppressWarnings(as.numeric(demand))
  probability <- suppressWarnings(as.numeric(probability))
  if (!length(demand)) inv_stop("Discrete demand: enter at least one row.")
  bad <- which(is.na(demand) | !is.finite(demand))
  if (length(bad)) inv_stop("Discrete demand: enter a demand value in row ", bad[1], ".")
  bad <- which(is.na(probability) | !is.finite(probability))
  if (length(bad)) inv_stop("Discrete demand: enter a probability in row ", bad[1], ".")
  if (any(demand < 0)) inv_stop("Discrete demand: demand cannot be negative (row ", which(demand < 0)[1], ").")
  if (any(probability < 0)) inv_stop("Discrete demand: probabilities cannot be negative (row ", which(probability < 0)[1], ").")
  if (abs(sum(probability) - 1) > 1e-6) inv_stop(sprintf("Discrete demand: probabilities must sum to 1 (current sum %s).", inv_fmt(sum(probability))))
  # A sum within the tolerance is scaled to exactly 1, so the cumulative probability always reaches the critical ratio.
  probability <- probability / sum(probability)
  values <- sort(unique(demand))
  data.frame(demand = values, probability = vapply(values, function(value) sum(probability[demand == value]), numeric(1)))
}

# Do the probability and the frequency column of a file describe the same demand? Both are checked on their own,
# repeated demand values are merged and the shares are compared per demand value. Probabilities are usually written
# rounded, so a share may differ by half a unit of their last decimal (two decimals at least). Two columns that give
# different targets at the critical ratio are never the same. NA when neither column can be used.
inv_same_distribution <- function(demand, probability, frequency, ratio = NULL) {
  demand <- suppressWarnings(as.numeric(demand))
  count <- suppressWarnings(as.numeric(frequency))
  p <- tryCatch(inv_newsvendor_table(demand, probability), error = function(e) NULL)
  f <- if (!anyNA(count) && all(count >= 0) && sum(count) > 0) tryCatch(inv_newsvendor_table(demand, count / sum(count)), error = function(e) NULL)
  if (is.null(p) && is.null(f)) return(NA)
  if (is.null(p) || is.null(f)) return(FALSE)
  text <- format(suppressWarnings(as.numeric(probability)), scientific = FALSE, digits = 15, trim = TRUE)
  decimals <- max(2L, nchar(sub("0+$", "", sub("^[^.]*[.]?", "", text))))
  # Rows with the same demand add up their rounding.
  repeats <- as.numeric(table(factor(demand, levels = p$demand)))
  if (any(abs(p$probability - f$probability) > repeats * 0.5 * 10^-decimals + 1e-9)) return(FALSE)
  target <- function(table) { total <- cumsum(table$probability); total[length(total)] <- 1; which(total >= ratio - 1e-9)[1L] }
  is.null(ratio) || target(p) == target(f)
}

inv_newsvendor <- function(unit_cost, price, salvage, penalty = 0, starting = 0, distribution) {
  c <- inv_value(unit_cost, "Unit cost c")
  p <- inv_value(price, "Selling price p")
  v <- inv_value(salvage, "Salvage value v")
  b <- inv_value(penalty, "Lost-customer penalty")
  u <- inv_value(starting, "Starting inventory u")
  co <- c - v
  cu <- p - c + b
  if (co <= 0) inv_stop("Overage cost c - v must be positive: the salvage value must be below the unit cost.")
  if (cu <= 0) inv_stop("Underage cost p - c + penalty must be positive: the selling price plus penalty must exceed the unit cost.")
  cr <- cu / (cu + co)
  if (identical(distribution$type, "normal")) {
    mu <- inv_value(distribution$mean, "Mean demand")
    sigma <- inv_value(distribution$sd, "Standard deviation of demand")
    q_star <- max(0, if (sigma > 0) mu + sigma * stats::qnorm(cr) else mu)
    target <- inv_ceiling(q_star)
    loss <- function(y) {
      if (sigma == 0) return(c(over = max(y - mu, 0), short = max(mu - y, 0)))
      z <- (y - mu) / sigma
      c(over = (y - mu) * stats::pnorm(z) + sigma * stats::dnorm(z),
        short = (mu - y) * (1 - stats::pnorm(z)) + sigma * stats::dnorm(z))
    }
    table <- NULL
    z <- if (sigma > 0) stats::qnorm(cr) else NA_real_
  } else if (identical(distribution$type, "discrete")) {
    table <- inv_newsvendor_table(distribution$table$demand, distribution$table$probability)
    table$cumulative <- cumsum(table$probability)
    table$cumulative[nrow(table)] <- 1
    pick <- which(table$cumulative >= cr - 1e-9)[1]
    q_star <- table$demand[pick]
    target <- inv_ceiling(q_star)
    table$target <- seq_len(nrow(table)) == pick
    loss <- function(y) c(over = sum(table$probability * pmax(y - table$demand, 0)),
                          short = sum(table$probability * pmax(table$demand - y, 0)))
    mu <- sum(table$demand * table$probability)
    sigma <- sqrt(sum(table$probability * (table$demand - mu)^2))
    z <- NA_real_
  } else inv_stop("Choose a demand distribution.")
  order <- max(0, target - u)
  stock <- u + order
  expected <- loss(stock)
  list(method = "newsvendor", unit_cost = c, price = p, salvage = v, penalty = b, starting = u,
       overage = co, underage = cu, critical_ratio = cr, z = z, distribution = distribution$type,
       mean = mu, sd = sigma, table = table, q_star = q_star, target = target, order = order,
       stock = stock, expected_over = unname(expected["over"]), expected_short = unname(expected["short"]),
       expected_loss = co * unname(expected["over"]) + cu * unname(expected["short"]))
}
