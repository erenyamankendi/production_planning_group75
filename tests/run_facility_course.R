# Original Assignment 4 examples with hand-calculated results.
local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  app <- if (is.na(script)) getwd() else dirname(dirname(normalizePath(script)))
  for (file in c("facility_layout_core.R", "facility_location_core.R"))
    sys.source(file.path(app, "R", file), envir = environment())

  passed <- 0L; failed <- 0L
  check <- function(name, code) {
    ok <- tryCatch({ force(code); TRUE }, error = function(e) {
      cat("FAIL", name, "-", conditionMessage(e), "\n"); FALSE
    })
    if (ok) { passed <<- passed + 1L; cat("PASS", name, "\n") } else failed <<- failed + 1L
  }

  # All reference values are exact integers. Allow only floating-point noise.
  same <- function(actual, expected) {
    if (!isTRUE(all.equal(as.numeric(actual), expected, tolerance = 1e-9, scale = 1)))
      stop(sprintf("expected %s, got %s", paste(expected, collapse = ", "), paste(actual, collapse = ", ")))
  }

  check("Example 1: directed from-to costs", {
    trips <- rbind(c(0, 5, 3), c(0, 0, 4), c(0, 2, 0))
    distances <- rbind(c(0, 4, 6), c(4, 0, 3), c(6, 3, 0))
    chart <- fl_from_to(trips, distances, 2)
    # A to B costs 40, A to C costs 36, B to C costs 24 and C to B costs 12.
    same(chart$row_totals, c(76, 24, 12))
    same(chart$column_totals, c(0, 52, 60))
    same(chart$total_cost, 112)
  })

  check("Example 2: minimum-cost Hungarian assignment", {
    costs <- rbind(M1 = c(9, 2, 7), M2 = c(6, 4, 3), M3 = c(5, 8, 1))
    colnames(costs) <- c("L1", "L2", "L3")
    result <- fl_assignment(costs)
    a <- result$assignment
    # The six permutations cost 14, 20, 9, 10, 21 and 16.
    stopifnot(identical(a$location[match(rownames(costs), a$machine)], c("L2", "L1", "L3")))
    same(result$total_cost, 9)
  })

  check("Example 3: CRAFT exchanges B-C then A-B", {
    flow <- rbind(A = c(0, 8, 3), B = c(0, 0, 1), C = c(0, 0, 0))
    colnames(flow) <- rownames(flow)
    positions <- rbind(A = c(0, 0), B = c(6, 0), C = c(2, 0))
    result <- fl_craft(flow, positions)
    steps <- subset(result$candidates, selected)
    # Cost = 8 AB + 3 AC + BC. Distances change from (6,2,4) to (2,6,4) to (2,4,6).
    same(result$initial_cost, 58)
    same(steps$cost, c(38, 34))
    stopifnot(identical(paste(pmin(steps$first, steps$second), pmax(steps$first, steps$second)),
                        c("B C", "A B")))
    same(result$final_cost, 34)
  })

  check("Example 4: weighted factor ranking", {
    scores <- cbind(A = c(90, 80, 60), B = c(70, 80, 100))
    ranking <- loc_factor_rating(c("Transport", "Labor", "Infrastructure"),
                                 c(0.5, 0.3, 0.2), scores)$ranking
    # A earns 45 + 24 + 12 and B earns 35 + 24 + 20.
    stopifnot(identical(ranking$site, c("A", "B")))
    same(ranking$weighted_score, c(81, 79))
  })

  check("Example 5: load-weighted centre of gravity", {
    points <- data.frame(name = LETTERS[1:3], x = c(0, 6, 0), y = c(0, 0, 8), load = c(10, 20, 10))
    candidate <- data.frame(name = "Depot", x = 3, y = 2)
    result <- loc_load_distance(points, candidate)
    # Weighted coordinate sums are 120 and 80 over 40 units of load.
    same(result$gravity, c(3, 2))
    same(result$scores$score, 240) # 10 * 5 + 20 * 5 + 10 * 9
  })

  check("Example 6: rectilinear single-facility weighted median", {
    points <- data.frame(name = LETTERS[1:3], x = c(0, 4, 8), y = c(0, 2, 4), load = c(2, 5, 2))
    rect <- loc_single_facility(points)$rectilinear
    # B carries 5 of 9 units. Each outer point contributes 2 * 6.
    same(c(rect$x, rect$y, rect$cost), c(4, 2, 24))
  })

  cat(sprintf("\nCourse example checks: %d passed; %d failed.\n", passed, failed))
  if (failed) quit(status = 1)
})
