# Course slide examples for the Inventory Planning calculations. Expected values
# are the results printed on the slides (weeks 10-12 and 13-14), not app output.
# Assignment 5 asks for order quantities rounded up to whole units.
local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  app <- if (is.na(script)) getwd() else dirname(dirname(normalizePath(script)))
  sys.source(file.path(app, "R", "inventory_core.R"), envir = environment())

  passed <- 0L; failed <- 0L
  check <- function(name, code) {
    ok <- tryCatch({ force(code); TRUE }, error = function(e) {
      cat("FAIL", name, "-", conditionMessage(e), "\n"); FALSE
    })
    if (ok) { passed <<- passed + 1L; cat("PASS", name, "\n") } else failed <<- failed + 1L
  }
  # tol is half of the last digit printed on the slide.
  same <- function(actual, slide, tol) if (any(abs(actual - slide) > tol + 1e-9))
    stop(sprintf("slide %s, app %s", paste(slide, collapse = ", "), paste(signif(actual, 8), collapse = ", ")))

  check("EOQ Example 1 (slide 18): order 75 units, annual cost $1,124.10", {
    r <- inv_eoq(936, 45, 15)
    same(r$q, 75, 0)
    same(r$costs[["ordering"]], 561.60, 0.005)
    same(r$costs[["holding"]], 562.50, 0.005)
    same(r$costs[["relevant"]], 1124.10, 0.005)
  })

  check("EOQ Example 2 (slide 19): order 97 units, annual cost $1,935", {
    r <- inv_eoq(3120, 30, 0.25 * 80)
    same(r$q, 97, 0)
    same(r$costs[["holding"]], 970, 0.5)
    same(r$costs[["ordering"]], 965, 0.5)
    same(r$costs[["relevant"]], 1935, 0.5)
  })

  check("EOQ Example 3 (slide 22): order 200 pumps when stock drops to 12", {
    r <- inv_eoq(1000, 10, 0.50, unit_cost = 5, lead_time_years = 3 / 250)
    same(r$q, 200, 0)
    same(r$r, 12, 0)
  })

  check("EPQ Example 4.3 (slide 35): Q* 745.36, annual cost $335.41", {
    r <- inv_epq(2500, 10000, 50, 0.30 * 2)
    same(r$q_star, 745, 0.5)
    same(r$costs[["relevant"]], 335.41, 0.005)
    # The slide rounds Q* to 745; Assignment 5 rounds up, so the app uses 746.
    same(r$q, 746, 0)
    same(r$max_inventory, 746 * 0.75, 0)
  })

  check("Quantity discount Example 4.4 (slide 41): order 500 bags, annual cost $198.10", {
    breaks <- data.frame(min_qty = c(1, 500, 1000), unit_price = c(0.30, 0.29, 0.28))
    r <- inv_discount(600, 8, breaks, "rate", rate_percent = 20)
    same(r$table$eoq, c(400, 406.84, 414.04), 0.005) # The slide drops the decimals.
    stopifnot(identical(r$table$realizable, c(TRUE, FALSE, FALSE)))
    same(r$table$total, c(204.00, 198.10, 200.80), 0.005)
    same(r$q, 500, 0)
  })

  check("Newsvendor Practice 1 (slide 50): bake 25 bagels", {
    demand <- data.frame(demand = seq(0, 35, 5),
                         probability = c(0.05, 0.10, 0.15, 0.20, 0.20, 0.15, 0.10, 0.05))
    r <- inv_newsvendor(0.08, 0.35, 0.03, distribution = list(type = "discrete", table = demand))
    same(r$critical_ratio, 0.844, 0.0005)
    same(r$table$cumulative, c(0.05, 0.15, 0.30, 0.50, 0.70, 0.85, 0.95, 1.00), 0.005)
    same(r$target, 25, 0)
  })

  cat(sprintf("\nCourse example checks: %d passed; %d failed.\n", passed, failed))
  if (failed) quit(status = 1)
})
