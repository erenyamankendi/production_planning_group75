# Facility Location calculations. Inputs and results do not depend on a Shiny session.
loc_numbers <- function(values, count, label, nonnegative = FALSE) {
  if (!is.numeric(values) || length(values) != count || any(!is.finite(values)))
    stop(paste(label, "must contain one finite number per entry."), call. = FALSE)
  if (nonnegative && any(values < 0))
    stop(paste(label, "must be nonnegative."), call. = FALSE)
  as.numeric(values)
}

loc_names <- function(values, label) {
  values <- trimws(as.character(values))
  if (!length(values) || anyNA(values) || any(!nzchar(values)) || anyDuplicated(values))
    stop(paste(label, "must be nonempty and unique."), call. = FALSE)
  values
}

loc_finite <- function(values) {
  if (any(!is.finite(values)))
    stop("The calculation exceeds the numeric range. Rescale the input units.", call. = FALSE)
  values
}

# Decimal inputs such as 1.1 x 2600 put equal costs a few rounding units apart, so the comparison is relative.
loc_equal <- function(a, b) {
  abs(a - b) <= 1e-12 * pmax(abs(a), abs(b))
}

loc_ranks <- function(values, decreasing = FALSE) {
  index <- order(values, decreasing = decreasing)
  ordered <- values[index]
  starts <- !loc_equal(head(ordered, -1), tail(ordered, -1))
  ranks <- integer(length(values))
  ranks[index] <- cummax(seq_along(ordered) * c(TRUE, starts))
  ranks
}

loc_factor_rating <- function(factors, weights, scores) {
  factors <- loc_names(factors, "Factor names")
  weights <- loc_numbers(weights, length(factors), "Weights", nonnegative = TRUE)
  if (!any(weights > 0)) stop("At least one factor needs a positive weight.", call. = FALSE)
  scores <- as.matrix(scores)
  sites <- loc_names(colnames(scores), "Site names")
  if (!is.numeric(scores) || nrow(scores) != length(factors) || any(!is.finite(scores)))
    stop("Enter a finite score for each factor and site.", call. = FALSE)
  contributions <- loc_finite(sweep(scores, 1L, weights, `*`))
  dimnames(contributions) <- list(factors, sites)
  totals <- unname(loc_finite(colSums(contributions)))
  ranking <- data.frame(site = sites, weighted_score = totals, rank = loc_ranks(totals, TRUE))
  list(ranking = ranking[order(ranking$rank), , drop = FALSE], contributions = contributions)
}

loc_break_even <- function(sites, fixed, variable, volume) {
  sites <- loc_names(sites, "Site names")
  fixed <- loc_numbers(fixed, length(sites), "Fixed costs", nonnegative = TRUE)
  variable <- loc_numbers(variable, length(sites), "Variable costs", nonnegative = TRUE)
  volume <- loc_numbers(volume, 1L, "Volume", nonnegative = TRUE)
  total <- loc_finite(fixed + variable * volume)
  costs <- data.frame(site = sites, fixed = fixed, variable = variable, total_cost = total)
  crossovers <- data.frame(site_a = character(), site_b = character(),
                           volume = numeric(), status = character())
  if (length(sites) > 1L) {
    pairs <- utils::combn(seq_along(sites), 2L)
    a <- pairs[1L, ]
    b <- pairs[2L, ]
    slopes_differ <- !loc_equal(variable[a], variable[b])
    q <- rep(NA_real_, length(a))
    q[slopes_differ] <- loc_finite((fixed[b] - fixed[a])[slopes_differ] /
                                    (variable[a] - variable[b])[slopes_differ])
    status <- ifelse(loc_equal(fixed[a], fixed[b]), "identical", "parallel")
    status[slopes_differ] <- ifelse(q[slopes_differ] < 0, "negative volume", "crossing")
    crossovers <- data.frame(site_a = sites[a], site_b = sites[b], volume = q, status = status)
  }
  list(costs = costs, cheapest = sites[loc_equal(total, min(total))], crossovers = crossovers,
       ranges = loc_cost_envelope(sites, fixed, variable))
}

# Volume ranges where each site has the lowest total cost F + vQ (the lower envelope of the cost
# lines for Q >= 0). Start with the lowest fixed cost; a line with a lower variable cost takes over
# at the earliest crossing, and the line that falls fastest wins when several cross at one volume.
loc_cost_envelope <- function(sites, fixed, variable) {
  # Costs are compared with each other only, so the answer is the same in any currency or unit.
  group <- function(i) which(loc_equal(fixed, fixed[i]) & loc_equal(variable, variable[i]))
  # Volume where line i crosses the current line, and how far rounding can move it.
  cross <- function(i) (fixed[i] - fixed[current]) / (variable[current] - variable[i])
  blur <- function(i) 8 * .Machine$double.eps * ((fixed[i] + fixed[current]) + cross(i) * (variable[i] + variable[current])) / (variable[current] - variable[i])
  start <- which(loc_equal(fixed, min(fixed)))
  current <- start[which.min(variable[start])]
  from <- 0
  rows <- list()
  repeat {
    steeper <- which(variable < variable[current] & !loc_equal(variable, variable[current]))
    ahead <- steeper[cross(steeper) >= from - blur(steeper)]
    if (!length(ahead)) {
      rows[[length(rows) + 1L]] <- data.frame(from = from, to = Inf, site = paste(sites[group(current)], collapse = ", "))
      break
    }
    crossing <- cross(ahead)
    first <- min(crossing)
    near <- ahead[which.min(crossing)]
    tied <- ahead[crossing - first <= blur(ahead) + blur(near)]
    following <- tied[which.min(variable[tied])]
    if (first - from > blur(near)) {
      rows[[length(rows) + 1L]] <- data.frame(from = from, to = first, site = paste(sites[group(current)], collapse = ", "))
    }
    current <- following
    from <- max(from, first)
  }
  do.call(rbind, rows)
}

loc_points <- function(points, with_load = TRUE) {
  fields <- c("name", "x", "y", if (with_load) "load")
  if (!is.data.frame(points) || !all(fields %in% names(points)))
    stop(paste("Required columns are", paste(fields, collapse = ", "), "."), call. = FALSE)
  points <- points[fields]
  points$name <- loc_names(points$name, "Point names")
  points$x <- loc_numbers(points$x, nrow(points), "X coordinates")
  points$y <- loc_numbers(points$y, nrow(points), "Y coordinates")
  if (with_load) {
    points$load <- loc_numbers(points$load, nrow(points), "Loads", nonnegative = TRUE)
    if (!any(points$load > 0)) stop("At least one point needs a positive load.", call. = FALSE)
  }
  points
}

loc_gravity <- function(points) {
  weights <- points$load / max(points$load)
  weights <- weights / sum(weights)
  # Centering preserves small coordinate differences when the map origin is far away.
  c(x = loc_finite(points$x[1L] + sum(weights * (points$x - points$x[1L]))),
    y = loc_finite(points$y[1L] + sum(weights * (points$y - points$y[1L]))))
}

loc_distance <- function(dx, dy, metric) {
  if (metric == "rectilinear") return(loc_finite(abs(dx) + abs(dy)))
  scale <- pmax(abs(dx), abs(dy))
  denominator <- ifelse(scale == 0, 1, scale)
  loc_finite(scale * sqrt((dx / denominator)^2 + (dy / denominator)^2))
}

loc_load_distance <- function(points, candidates, metric = "rectilinear") {
  metric <- match.arg(metric, c("rectilinear", "euclidean"))
  points <- loc_points(points)
  active <- points[points$load > 0, , drop = FALSE]
  candidates <- loc_points(candidates, with_load = FALSE)
  scores <- vapply(seq_len(nrow(candidates)), function(i) {
    distances <- loc_distance(active$x - candidates$x[i], active$y - candidates$y[i], metric)
    loc_finite(sum(active$load * distances))
  }, numeric(1))
  ranking <- data.frame(site = candidates$name, score = scores, rank = loc_ranks(scores))
  list(scores = ranking[order(ranking$rank), , drop = FALSE], gravity = loc_gravity(active))
}

loc_median_axis <- function(points, axis) {
  order_axis <- order(points[[axis]], seq_len(nrow(points)))
  coordinate <- points[[axis]][order_axis]
  weight <- points$load[order_axis]
  cumulative <- loc_finite(cumsum(weight))
  half <- sum(weight) / 2
  reverse_cumulative <- rev(cumsum(rev(weight)))
  reaches_half <- function(total) total >= half | loc_equal(total, half)
  lower <- min(coordinate[weight > 0 & reaches_half(cumulative)])
  upper <- max(coordinate[weight > 0 & reaches_half(reverse_cumulative)])
  list(range = c(lower, upper),
       table = data.frame(point = points$name[order_axis], coordinate = coordinate,
                          weight = weight, cumulative_weight = cumulative))
}

# Modified Weiszfeld step. At an occupied iterate its load is a subgradient
# ball: remain there if optimal, or damp the ordinary step towards the other points.
loc_weiszfeld_step <- function(x, y, weights, at, tolerance) {
  dx <- x - at[1L]
  dy <- y - at[2L]
  distance <- loc_distance(dx, dy, "euclidean")
  other <- distance > 0
  if (!any(other)) return(list(position = at, stationary = TRUE, converged = TRUE))
  ux <- dx[other] / distance[other]
  uy <- dy[other] / distance[other]
  residual <- loc_distance(sum(weights[other] * ux), sum(weights[other] * uy), "euclidean")
  on_point <- sum(weights[!other])
  if (residual <= on_point)
    return(list(position = at, stationary = TRUE, converged = TRUE))
  inverse <- weights[other] * (min(distance[other]) / distance[other])
  # Computing displacement is more accurate than averaging absolute coordinates.
  shift <- c(sum(inverse * dx[other]), sum(inverse * dy[other])) / sum(inverse)
  list(position = at + (1 - on_point / residual) * shift, stationary = FALSE,
       converged = on_point == 0 && residual <= tolerance)
}

# On narrow maps, ordinary Weiszfeld steps can be short even far from the
# minimum. Minimize the same objective along its descent direction. The
# directional derivative is monotone, including its interval at a data point.
loc_weiszfeld_line_search <- function(x, y, weights, at, proposed) {
  delta <- proposed - at
  length_delta <- loc_distance(delta[1L], delta[2L], "euclidean")
  if (length_delta == 0) return(proposed)
  u <- delta / length_delta
  dx <- x - at[1L]
  dy <- y - at[2L]
  along <- dx * u[1L] + dy * u[2L]
  across <- dy * u[1L] - dx * u[2L]
  low <- 0
  high <- max(along)
  if (high <= 0) return(proposed)
  for (i in seq_len(64L)) {
    step <- low + (high - low) / 2
    if (step == low || step == high) break
    distance <- loc_distance(step - along, across, "euclidean")
    other <- distance > 0
    slope <- sum(weights[other] * ((step - along[other]) / distance[other]))
    at_point <- sum(weights[!other])
    if (abs(slope) <= at_point) break
    if (slope < 0) low <- step else high <- step
  }
  at + step * u
}

loc_weiszfeld <- function(points, gravity, rectilinear, tolerance, max_iterations) {
  weights <- points$load / max(points$load)
  weights <- weights / sum(weights)
  # Work in local coordinates so tolerances do not depend on map translation or units.
  x <- points$x - points$x[1L]
  y <- points$y - points$y[1L]
  scale <- max(abs(loc_finite(c(x, y))))
  if (scale == 0) scale <- 1
  x <- x / scale
  y <- y / scale
  origin <- c(points$x[1L], points$y[1L])
  at <- c(sum(weights * x), sum(weights * y))
  checked <- rep(FALSE, length(x))
  # Convexity gives a global certificate at a demand coordinate v: the norm of
  # the resultant of the other unit-direction forces is at most the load at v.
  # Checking each coordinate once avoids repeatedly testing an asymptotic limit.
  check_vertices <- function(indices) {
    for (i in indices) {
      if (checked[i]) next
      checked[x == x[i] & y == y[i]] <<- TRUE
      if (loc_weiszfeld_step(x, y, weights, c(x[i], y[i]), 0)$stationary) return(i)
    }
    integer()
  }
  median_distance <- loc_distance((points$x - rectilinear[1L]) / scale,
                                  (points$y - rectilinear[2L]) / scale, "euclidean")
  certified <- check_vertices(c(which.min(median_distance), which.max(weights)))
  history <- list()
  write_row <- function(i, xy, physical, step, update) {
    cost <- loc_finite(sum(points$load * (loc_distance(x - xy[1L], y - xy[2L], "euclidean") * scale)))
    data.frame(iteration = i, x = unname(physical[1L]), y = unname(physical[2L]),
               cost = cost, step = step, update = update)
  }
  history[[1L]] <- write_row(0L, at, gravity, 0, "Centre of gravity")
  n <- 1L
  status <- "Iteration limit reached"
  repeat {
    advance <- loc_weiszfeld_step(x, y, weights, at, tolerance)
    if (advance$stationary) {
      status <- "Converged"
      break
    }
    if (n > max_iterations) {
      if (advance$converged && !length(certified)) status <- "Converged"
      break
    }
    proposed <- advance$position
    update <- "Weiszfeld"
    distance <- loc_distance(x - proposed[1L], y - proposed[2L], "euclidean")
    nearest <- which.min(distance)
    if (!length(certified)) certified <- check_vertices(nearest)
    if (!length(certified) && n == max_iterations && !advance$converged)
      certified <- check_vertices(order(distance))
    if (advance$converged && !length(certified)) {
      status <- "Converged"
      break
    }
    if (length(certified) && (n > 1L || n == max_iterations || all(proposed == at))) {
      proposed <- c(x[certified], y[certified])
      update <- "Certified demand point"
    } else if (!length(certified) && distance[nearest] <= 8 * .Machine$double.eps) {
      # Resume the singular step if arithmetic rounded an iterate onto a site.
      proposed <- loc_weiszfeld_step(x, y, weights, c(x[nearest], y[nearest]), 0)$position
    } else if (!length(certified) && n %% 25L == 0L &&
               history[[n]]$step >= 0.95 * history[[n - 8L]]$step) {
      proposed <- loc_weiszfeld_line_search(x, y, weights, at, proposed)
      update <- "Weiszfeld line search"
    }
    step <- loc_distance(proposed[1L] - at[1L], proposed[2L] - at[2L], "euclidean")
    if (step == 0) {
      status <- "Numerical precision reached"
      break
    }
    at <- proposed
    physical <- if (update == "Certified demand point") c(points$x[certified], points$y[certified]) else
      loc_finite(origin + at * scale)
    history[[n + 1L]] <- write_row(n, at, physical, step * scale, update)
    n <- n + 1L
  }
  history <- do.call(rbind, history[seq_len(n)])
  list(x = history$x[n], y = history$y[n], cost = history$cost[n],
       converged = status == "Converged", status = status, iterations = history)
}

loc_single_facility <- function(points, tolerance = 1e-8, max_iterations = 1000L) {
  points <- loc_points(points)
  active <- points[points$load > 0, , drop = FALSE]
  tolerance <- loc_numbers(tolerance, 1L, "Tolerance")
  if (tolerance <= 0 || tolerance >= 1)
    stop("Tolerance must be greater than 0 and less than 1.", call. = FALSE)
  max_iterations <- loc_numbers(max_iterations, 1L, "Maximum iterations")
  if (max_iterations < 1 || max_iterations >= .Machine$integer.max ||
      max_iterations != floor(max_iterations))
    stop("Maximum iterations must be a positive integer.", call. = FALSE)
  x_axis <- loc_median_axis(points, "x")
  y_axis <- loc_median_axis(points, "y")
  x <- x_axis$range[1L]
  y <- y_axis$range[1L]
  cost <- loc_finite(sum(active$load * loc_distance(active$x - x, active$y - y, "rectilinear")))
  gravity <- loc_gravity(active)
  list(gravity = gravity,
       rectilinear = list(x = x, y = y, cost = cost,
                          x_range = x_axis$range, y_range = y_axis$range,
                          x_table = x_axis$table, y_table = y_axis$table),
       euclidean = loc_weiszfeld(active, gravity, c(x, y), tolerance, as.integer(max_iterations)))
}
