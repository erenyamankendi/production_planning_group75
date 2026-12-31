# Numerical references for the facility layout and location modules.
local({
  scripts <- vapply(sys.frames(), function(frame) {
    if (is.character(frame$ofile)) frame$ofile else ""
  }, character(1))
  scripts <- scripts[nzchar(scripts)]
  args <- grep("^--file=", commandArgs(), value = TRUE)
  script <- if (length(scripts)) tail(scripts, 1L) else sub("^--file=", "", args[1L])
  app <- dirname(dirname(normalizePath(script)))
  for (path in list.files(file.path(app, "R"), pattern = "^facilit.*[.]R$", full.names = TRUE)) {
    sys.source(path, envir = environment())
  }
  near <- function(actual, expected, tolerance = 1e-8) {
    stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected), tolerance = tolerance)))
  }
  must_fail <- function(expr) {
    stopifnot(inherits(tryCatch({force(expr); NULL}, error = identity), "error"))
  }

  departments <- c("Cut", "Paint", "Pack")
  trips <- matrix(c(0, 3, 6, 1, 0, 2, 0, 1, 0), 3, byrow = TRUE,
                  dimnames = list(departments, departments))
  distances <- matrix(c(0, 4, 2, 4, 0, 3, 2, 3, 0), 3, byrow = TRUE,
                       dimnames = list(departments, departments))
  chart <- fl_from_to(trips, distances, 2)
  expected <- matrix(c(0, 24, 24, 8, 0, 12, 0, 6, 0), 3, byrow = TRUE)
  near(chart$cost, expected)
  near(chart$row_totals, c(48, 20, 6))
  near(chart$column_totals, c(8, 30, 36))
  near(chart$total_cost, 74)
  stopifnot(identical(unname(chart$largest), expected == 24))
  decimal_trips <- matrix(c(0, 1, 3, 0), 2)
  decimal_distances <- matrix(c(0, 0.3, 0.1, 0), 2)
  for (unit in c(1, 1e-120)) {
    decimal_chart <- fl_from_to(decimal_trips, decimal_distances, unit)
    stopifnot(identical(unname(decimal_chart$largest), decimal_trips > 0))
  }
  reordered_distances <- distances[rev(departments), departments[c(2L, 3L, 1L)]]
  near(fl_from_to(trips, reordered_distances, 2)$cost, expected)
  cat("PASS directed from-to costs, margins, and all tied largest cells.\n")

  # Enumerate all injective real-machine assignments for small independent references.
  reference_assignment <- function(cost) {
    choices <- expand.grid(rep(list(seq_len(ncol(cost))), nrow(cost)))
    locations <- as.matrix(choices)
    min(apply(locations, 1L, function(cols) {
      if (anyDuplicated(cols)) return(Inf)
      sum(cost[cbind(seq_len(nrow(cost)), cols)])
    }))
  }
  set.seed(75)
  for (case in seq_len(20L)) {
    machines <- 1L + (case %% 4L)
    sites <- machines + (case %% 2L)
    cost <- matrix(sample(0:18, machines * sites, replace = TRUE), machines,
                   dimnames = list(paste0("M", seq_len(machines)), paste0("S", seq_len(sites))))
    # Leave the diagonal feasible and forbid a different subset in each case.
    cost[row(cost) != col(cost) & matrix(runif(length(cost)), machines) < 0.35] <- Inf
    input <- cost
    input[!is.finite(cost)] <- "M"
    solved <- fl_assignment(input)
    near(solved$total_cost, reference_assignment(cost))
    assignment <- solved$assignment
    real <- assignment[!assignment$dummy, , drop = FALSE]
    stopifnot(nrow(real) == machines, nrow(assignment) == sites,
              anyDuplicated(assignment$location) == 0L,
              setequal(real$machine, rownames(cost)), all(assignment$cost[assignment$dummy] == 0))
    near(real$cost, cost[cbind(match(real$machine, rownames(cost)), match(real$location, colnames(cost)))])
    near(sum(real$cost), solved$total_cost)
  }
  forbidden <- matrix(c("2", "M", "M", "1", "M", "M", "M", "5", "3"), 3, byrow = TRUE)
  must_fail(fl_assignment(forbidden))
  cat("PASS Hungarian solutions against enumeration, forbidden edges, infeasibility, and dummies.\n")

  # Every unordered pair has a unique table position even in the iteration with no improving swap.
  ids <- LETTERS[1:4]
  positions <- cbind(x = c(0, 3, 1, 7), y = c(0, 0, 7, 4))
  rownames(positions) <- ids
  flow <- matrix(c(0, 4, 3, 5, 1, 0, 5, 4, 1, 1, 0, 3, 0, 1, 4, 0),
                 4L, byrow = TRUE, dimnames = list(ids, ids))
  craft <- fl_craft(flow, positions)
  near(craft$initial_cost, 259)
  near(craft$final_cost, 243)
  near(craft$centroids, positions[c(4, 3, 1, 2), , drop = FALSE])
  expected_costs <- matrix(c(257, 257, 256, 262, 259, 255,
                             261, 248, 261, 263, 254, 259,
                             264, 255, 257, 253, 243, 256,
                             249, 254, 267, 257, 248, 247), 4L, byrow = TRUE)
  expected_baselines <- c(259, 255, 248, 243)
  pairs <- combn(ids, 2L, FUN = function(pair) paste(pair, collapse = "-"))
  trace <- craft$candidates
  stopifnot(nrow(trace) == length(expected_costs))
  for (step in seq_along(expected_baselines)) {
    rows <- trace[trace$iteration == step, , drop = FALSE]
    key <- paste(pmin(rows$first, rows$second), pmax(rows$first, rows$second), sep = "-")
    stopifnot(setequal(key, pairs))
    rows <- rows[match(pairs, key), , drop = FALSE]
    baseline <- expected_baselines[step]
    near(rows$baseline, rep(baseline, length(pairs)))
    near(rows$cost, expected_costs[step, ])
    near(rows$saving, baseline - expected_costs[step, ])
    stopifnot(identical(as.logical(rows$selected), rows$cost == min(rows$cost) & rows$cost < baseline))
  }
  decimal_flow <- matrix(0, 3, 3)
  decimal_flow[1L, 2L] <- 1
  decimal_layout <- fl_craft(decimal_flow, cbind(x = c(0, 0.1, 0.3), y = c(0, 0.2, 0)))
  stopifnot(nrow(decimal_layout$candidates) == 3L, !any(decimal_layout$candidates$selected),
            all(decimal_layout$candidates$saving <= 0))
  cat("PASS CRAFT initial layout, all 24 reference exchanges, decimal ties, and terminal local optimum.\n")

  scores <- cbind(Port = c(90, 30), Rail = c(70, 90), Road = c(80, 60))
  rating <- loc_factor_rating(c("Access", "Recruitment"), c(0.75, 0.25), scores)
  ranks <- rating$ranking[match(colnames(scores), rating$ranking$site), ]
  near(rating$contributions, scores * c(0.75, 0.25))
  near(ranks$weighted_score, c(75, 75, 75))
  near(ranks$rank, c(1, 1, 1))
  alternative <- loc_factor_rating(c("Access", "Recruitment"), c(0.25, 0.75), scores)
  near(alternative$ranking$rank[match(colnames(scores), alternative$ranking$site)], c(3, 1, 2))
  cat("PASS individual factor contributions, ranked totals and ties.\n")

  sites <- c("A", "B", "C", "D")
  fixed <- c(10, 20, 30, 10)
  variable <- c(5, 3, 5, 5)
  crossing <- loc_break_even(sites, fixed, variable, 5)
  near(crossing$costs$total_cost[match(sites, crossing$costs$site)], c(35, 35, 55, 35))
  stopifnot(setequal(crossing$cheapest, c("A", "B", "D")))
  line_pairs <- crossing$crossovers
  stopifnot(nrow(line_pairs) == 6L)
  at <- function(a, b) {
    row <- line_pairs[(line_pairs$site_a == a & line_pairs$site_b == b) |
                      (line_pairs$site_a == b & line_pairs$site_b == a), , drop = FALSE]
    stopifnot(nrow(row) == 1L)
    row
  }
  near(at("A", "B")$volume, 5)
  near(at("B", "C")$volume, -5)
  stopifnot(at("B", "C")$status == "negative volume")
  stopifnot(at("A", "C")$status == "parallel", at("A", "D")$status == "identical")
  stopifnot(identical(unname(loc_break_even(sites, fixed, variable, 10)$cheapest), "B"))
  cat("PASS cost at volume, pairwise crossovers, parallel/coincident lines and cheapest-site ties.\n")

  # Lecture example (AC Delco) and final study problem 3: the volume ranges of the crossover chart.
  delco <- loc_break_even(c("Akron", "Bowling Green", "Chicago"), c(30000, 60000, 110000), c(75, 45, 25), 2000)
  stopifnot(identical(delco$ranges$site, c("Akron", "Bowling Green", "Chicago")))
  near(delco$ranges$from, c(0, 1000, 2500)); near(delco$ranges$to, c(1000, 2500, Inf))
  near(120 * 2000 - min(delco$costs$total_cost), 90000)
  final_p3 <- loc_break_even(c("Ankara", "Eskisehir", "Kocaeli"), c(2e6, 3.5e6, 6e6), c(900, 600, 350), 6000)
  near(final_p3$ranges$from, c(0, 5000, 10000)); stopifnot(identical(final_p3$ranges$site, c("Ankara", "Eskisehir", "Kocaeli")))
  # Identical lines share a range, a line above the envelope never appears, and three lines may meet at one volume.
  stopifnot(identical(loc_cost_envelope(c("A", "B", "C", "D"), c(10, 10, 30, 50), c(5, 5, 1, 1))$site, c("A, B", "C")),
            identical(loc_cost_envelope(c("A", "B", "C"), c(0, 10, 20), c(3, 2, 1))$site, c("A", "C")))
  # Brute force: at volumes inside every range, its site has the lowest cost; at other volumes no range claims it.
  set.seed(4)
  for (case in 1:400) {
    n <- sample(1:6, 1)
    fixed <- round(runif(n, 0, 100)); variable <- round(runif(n, 0, 10))
    if (case %% 3 == 0) { fixed[n] <- fixed[1]; variable[n] <- variable[1] }
    names <- paste0("S", seq_len(n))
    ranges <- loc_cost_envelope(names, fixed, variable)
    stopifnot(ranges$from[1] == 0, is.infinite(ranges$to[nrow(ranges)]),
              all(head(ranges$to, -1) == ranges$from[-1]), all(ranges$to > ranges$from))
    edges <- c(ranges$from, head(ranges$to, -1))
    for (row in seq_len(nrow(ranges))) {
      upper <- if (is.finite(ranges$to[row])) ranges$to[row] else ranges$from[row] + 1000
      for (q in seq(ranges$from[row], upper, length.out = 7)[2:6]) {
        cost <- fixed + variable * q
        best <- names[abs(cost - min(cost)) <= 1e-9 * max(1, min(cost))]
        if (any(abs(q - edges) < 1e-9)) next
        stopifnot(setequal(strsplit(ranges$site[row], ", ", fixed = TRUE)[[1]], best))
      }
    }
  }
  cat("PASS cheapest site by volume range: lecture example, course problem 3 and a brute-force search.\n")

  points <- data.frame(name = c("West", "East", "North"), x = c(0, 4, 2),
                       y = c(0, 0, 2), load = c(1, 1, 1))
  candidates <- data.frame(name = c("Centre", "Corner"), x = c(2, 0), y = c(0, 0))
  manhattan <- loc_load_distance(points, candidates, "rectilinear")
  euclidean <- loc_load_distance(points, candidates, "euclidean")
  near(manhattan$scores$score[match(candidates$name, manhattan$scores$site)], c(6, 8))
  near(euclidean$scores$score[match(candidates$name, euclidean$scores$site)], c(6, 4 + sqrt(8)))
  near(manhattan$gravity, c(2, 2/3))
  loaded <- points
  loaded$load <- c(1, 3, 2)
  weighted <- loc_load_distance(loaded, candidates, "rectilinear")
  near(weighted$gravity, c(8/3, 2/3))
  near(weighted$scores$score[match(candidates$name, weighted$scores$site)], c(12, 20))
  cat("PASS both load-distance metrics and load-weighted centre of gravity.\n")

  single <- loc_single_facility(points)
  rect <- single$rectilinear
  near(c(rect$x, rect$y, rect$cost), c(2, 0, 6))
  near(rect$x_table$coordinate, c(0, 2, 4))
  near(rect$y_table$coordinate, c(0, 0, 2))
  near(rect$x_table$cumulative_weight, c(1, 2, 3))
  near(rect$y_table$cumulative_weight, c(1, 2, 3))
  euc <- single$euclidean
  stopifnot(isTRUE(euc$converged), nrow(euc$iterations) > 1L)
  near(unlist(euc$iterations[1L, c("iteration", "x", "y")]), c(0, 2, 2/3))
  near(c(euc$x, euc$y, euc$cost), c(2, 2/sqrt(3), 2 + 2*sqrt(3)), tolerance = 1e-6)
  stopifnot(all(diff(euc$iterations$cost) <= 1e-9))
  limited <- loc_single_facility(points, max_iterations = 1L)$euclidean
  stopifnot(!limited$converged, identical(limited$iterations$iteration, 0:1))

  # The gravity start is exactly a demand point although the minimizer is elsewhere.
  singular <- data.frame(name = c("Left", "Start", "Heavy"), x = c(-4, 0, 1),
                         y = 0, load = c(1, 1, 4))
  moved <- loc_single_facility(singular)
  near(moved$gravity, c(0, 0))
  near(c(moved$euclidean$x, moved$euclidean$y, moved$euclidean$cost), c(1, 0, 6), 1e-6)
  near(moved$rectilinear$x_table$cumulative_weight, c(1, 2, 6))
  span <- data.frame(name = c("SW", "NE"), x = c(0, 8), y = c(0, 4), load = c(2, 2))
  interval <- loc_single_facility(span)$rectilinear
  near(interval$x_range, c(0, 8))
  near(interval$y_range, c(0, 4))
  near(interval$cost, 24)

  # Ordinary steps between nearly balanced endpoints can take many thousands
  # of iterations. The terminal row must identify the certified endpoint.
  balanced <- data.frame(name = c("West", "East"), x = c(0, 10), y = 0, load = c(1000, 1001))
  for (east_load in c(1001, 1000 + 1e-7)) {
    balanced$load[2L] <- east_load
    endpoint <- loc_single_facility(balanced)$euclidean
    near(c(endpoint$x, endpoint$y, endpoint$cost), c(10, 0, 10000))
    stopifnot(endpoint$converged, identical(endpoint$iterations$update,
              c("Centre of gravity", "Weiszfeld", "Certified demand point")))
  }
  # A light off-axis point can be close to the solution without being optimal.
  # By symmetry x=5; solving 2000*y/sqrt(25+y^2)=0.1 gives the interior y.
  thin <- data.frame(name = c("West", "East", "Other"), x = c(0, 10, 5),
                     y = c(0, 0, 0.01), load = c(1000, 1000, 0.1))
  interior <- loc_single_facility(thin)$euclidean
  near(c(interior$x, interior$y), c(5, 0.5 / sqrt(2000^2 - 0.1^2)), tolerance = 1e-7)
  stopifnot(interior$converged, !("Certified demand point" %in% interior$iterations$update))
  # On an asymmetric, narrow map the standard step makes very slow progress.
  # Reference coordinates solve the two zero-force equations to 50 digits.
  thin$x[3L] <- 8
  narrow <- loc_single_facility(thin)$euclidean
  near(narrow$x, 7.99999970480003, tolerance = 1e-7)
  stopifnot(abs(narrow$y - 0.000160000018056) < 1e-8, narrow$converged,
            identical(narrow$iterations$update[2:25], rep("Weiszfeld", 24L)),
            "Weiszfeld line search" %in% narrow$iterations$update,
            all(diff(narrow$iterations$cost) <= 1e-9))
  identical_points <- data.frame(name = c("A", "B", "Dormant"), x = c(4, 4, 900),
                                 y = c(-3, -3, 50), load = c(1, 2, 0))
  coincident <- loc_single_facility(identical_points)
  near(coincident$gravity, c(4, -3))
  near(c(coincident$euclidean$x, coincident$euclidean$y, coincident$euclidean$cost), c(4, -3, 0))
  stopifnot(coincident$euclidean$converged)
  points$load[] <- 0
  must_fail(loc_single_facility(points))
  # Equal decimal costs: 840 + 1.1 x 2600 = 60 + 1.4 x 2600 = 3700.
  stopifnot(identical(loc_break_even(c("A", "B"), c(840, 60), c(1.1, 1.4), 2600)$cheapest, c("A", "B")))
  nothing <- matrix(0, 2, 2, dimnames = list(c("A", "B"), c("A", "B")))
  stopifnot(!any(fl_from_to(nothing, nothing)$largest))
  cat("PASS weighted-median ranges, cumulative weights and Weiszfeld convergence from the gravity start.\n")
})
