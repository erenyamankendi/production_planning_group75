# Facility layout models. Matrix rows are origins or machines.
fl_matrix <- function(x, label) {
  if ((!is.matrix(x) && !is.data.frame(x)) || !nrow(x) || !ncol(x))
    stop(paste(label, "must be a nonempty table."), call. = FALSE)
  x <- as.matrix(x)
  for (labels in dimnames(x)) {
    if (anyNA(labels) || any(!nzchar(trimws(labels))) || anyDuplicated(labels))
      stop(paste(label, "must have unique, nonempty labels on each axis."), call. = FALSE)
  }
  x
}

fl_numbers <- function(x, label, nonnegative = TRUE) {
  x <- fl_matrix(x, label)
  if (!is.numeric(x) || any(!is.finite(x)))
    stop(paste(label, "must contain only finite numbers."), call. = FALSE)
  if (nonnegative && any(x < 0))
    stop(paste(label, "cannot contain negative values."), call. = FALSE)
  storage.mode(x) <- "double"
  x
}

fl_department_names <- function(n, ...) {
  for (labels in list(...)) if (!is.null(labels)) return(labels)
  paste("Department", seq_len(n))
}

fl_align_rows <- function(x, departments, label) {
  labels <- rownames(x)
  if (nrow(x) != length(departments) || (!is.null(labels) && !setequal(labels, departments)))
    stop(paste(label, "must cover exactly the same departments."), call. = FALSE)
  if (!is.null(labels)) x <- x[departments, , drop = FALSE]
  rownames(x) <- departments
  x
}

fl_square <- function(x, departments, label) {
  x <- fl_align_rows(x, departments, label)
  t(fl_align_rows(t(x), departments, label))
}

# Arithmetic on decimal inputs can put equal costs a few rounding units apart.
# Scale by the cost itself so tiny positive amounts stay distinguishable from zero.
fl_same_cost <- function(cost, reference) {
  abs(cost - reference) <= (4 * .Machine$double.eps) * reference
}

fl_from_to <- function(trips, distances, unit_cost = 1) {
  trips <- fl_numbers(trips, "Trips")
  distances <- fl_numbers(distances, "Distances")
  if (!is.numeric(unit_cost) || length(unit_cost) != 1L || !is.finite(unit_cost) || unit_cost < 0)
    stop("Cost per unit distance must be a finite nonnegative number.", call. = FALSE)
  departments <- fl_department_names(nrow(trips), rownames(trips), colnames(trips),
                                     rownames(distances), colnames(distances))
  trips <- fl_square(trips, departments, "Trips")
  distances <- fl_square(distances, departments, "Distances")
  cost <- if (unit_cost == 0) trips * 0 else trips * distances * unit_cost
  total_cost <- sum(cost)
  if (!is.finite(total_cost)) stop("Handling costs exceed the numeric range.", call. = FALSE)
  list(cost = cost, row_totals = rowSums(cost), column_totals = colSums(cost),
       total_cost = total_cost, largest = cost > 0 & fl_same_cost(cost, max(cost)))
}

# Shortest augmenting path implementation of the Hungarian method. Column 1
# is an artificial root. Forbidden edges have infinite slack and are never used.
fl_hungarian <- function(costs) {
  n <- nrow(costs)
  u <- numeric(n)
  v <- numeric(n + 1L)
  matched <- integer(n + 1L)
  for (machine in seq_len(n)) {
    matched[1L] <- machine
    column <- 1L
    visited <- rep(FALSE, n + 1L)
    slack <- rep(Inf, n + 1L)
    previous <- integer(n + 1L)
    repeat {
      visited[column] <- TRUE
      row <- matched[column]
      open <- which(!visited)
      reduced <- costs[row, open - 1L] - u[row] - v[open]
      improved <- reduced < slack[open]
      slack[open[improved]] <- reduced[improved]
      previous[open[improved]] <- column
      next_column <- open[which.min(slack[open])]
      step <- slack[next_column]
      if (!is.finite(step))
        stop("No feasible assignment covers all machines using the allowed locations.", call. = FALSE)
      u[matched[visited]] <- u[matched[visited]] + step
      v[visited] <- v[visited] - step
      slack[open] <- slack[open] - step
      column <- next_column
      if (matched[column] == 0L) break
    }
    while (column != 1L) {
      prior <- previous[column]
      matched[column] <- matched[prior]
      column <- prior
    }
  }
  order(matched[-1L])
}

fl_assignment <- function(costs) {
  costs <- fl_matrix(costs, "Assignment costs")
  if (is.character(costs)) {
    values <- trimws(as.vector(costs))
    forbidden <- toupper(values) %in% c("M", "INF", "+INF")
    values[forbidden] <- "Inf"
    parsed <- suppressWarnings(as.numeric(values))
    if (any(!forbidden & !is.finite(parsed)))
      stop("Enter a finite assignment cost or M for a forbidden pair.", call. = FALSE)
    costs <- matrix(parsed, nrow(costs), dimnames = dimnames(costs))
  }
  if (!is.numeric(costs) || anyNA(costs) || any(costs == -Inf))
    stop("Enter a finite assignment cost or M for a forbidden pair.", call. = FALSE)
  nr <- nrow(costs)
  n <- ncol(costs)
  if (nr > n) stop("There must be at least one distinct location per machine.", call. = FALSE)
  if (is.null(rownames(costs))) rownames(costs) <- paste("Machine", seq_len(nr))
  if (is.null(colnames(costs))) colnames(costs) <- paste("Location", seq_len(n))
  if (nr < n) {
    machine_names <- make.unique(c(rownames(costs), paste("Dummy", seq_len(n - nr))))
    costs <- rbind(costs, matrix(0, n - nr, n))
    rownames(costs) <- machine_names
  }
  # Keep the adjustments of the dual variables within floating-point range
  # for exceptionally large inputs. A power of two preserves binary precision.
  max_cost <- max(abs(costs[is.finite(costs)]), 0)
  scale <- if (max_cost > .Machine$double.xmax / (4 * n)) 2^ceiling(log2(4 * n)) else 1
  sites <- fl_hungarian(costs / scale)
  chosen <- costs[cbind(seq_len(n), sites)]
  total_cost <- sum(chosen)
  if (!is.finite(total_cost)) stop("Assignment costs exceed the numeric range.", call. = FALSE)
  list(assignment = data.frame(machine = rownames(costs), location = colnames(costs)[sites],
                               cost = unname(chosen), dummy = seq_len(n) > nr),
       total_cost = total_cost)
}

fl_craft <- function(flow, centroids) {
  flow <- fl_numbers(flow, "Flow")
  centroids <- fl_numbers(centroids, "Centroids", nonnegative = FALSE)
  if (ncol(centroids) != 2L) stop("Supply x and y coordinates for each centroid.", call. = FALSE)
  n <- nrow(flow)
  departments <- fl_department_names(n, rownames(flow), colnames(flow), rownames(centroids))
  flow <- fl_square(flow, departments, "Flow")
  centroids <- fl_align_rows(centroids, departments, "Centroids")
  colnames(centroids) <- c("x", "y")
  distance <- abs(outer(centroids[, 1L], centroids[, 1L], "-")) +
              abs(outer(centroids[, 2L], centroids[, 2L], "-"))
  if (any(!is.finite(distance))) stop("Centroid distances exceed the numeric range.", call. = FALSE)
  # Evaluate only directed edges with a positive off-diagonal flow. This
  # includes both directions when present, even when their flow values differ.
  edges <- which(flow > 0 & row(flow) != col(flow), arr.ind = TRUE)
  amounts <- flow[edges]
  objective <- function(locations) {
    index <- cbind(locations[edges[, 1L]], locations[edges[, 2L]])
    cost <- sum(amounts * distance[index])
    if (!is.finite(cost)) stop("Flow-distance costs exceed the numeric range.", call. = FALSE)
    cost
  }
  locations <- seq_len(n)
  initial <- current <- objective(locations)
  candidates <- data.frame(iteration = integer(), first = character(), second = character(),
                           baseline = numeric(), cost = numeric(), saving = numeric(), selected = logical())
  if (n >= 2L) {
    pairs <- utils::combn(n, 2L)
    history <- list()
    repeat {
      costs <- apply(pairs, 2L, function(pair) {
        swapped <- locations
        swapped[pair] <- swapped[rev(pair)]
        objective(swapped)
      })
      costs[fl_same_cost(costs, current)] <- current
      best <- which.min(costs)
      selected <- seq_along(costs) == best & costs < current
      iteration <- length(history) + 1L
      history[[iteration]] <- data.frame(iteration = iteration, first = departments[pairs[1L, ]],
        second = departments[pairs[2L, ]], baseline = current, cost = costs,
        saving = current - costs, selected = selected)
      if (!selected[best]) break
      pair <- pairs[, best]
      locations[pair] <- locations[rev(pair)]
      current <- costs[best]
    }
    candidates <- do.call(rbind, history)
  }
  final <- centroids[locations, , drop = FALSE]
  rownames(final) <- departments
  list(initial_cost = initial, final_cost = current, centroids = final, candidates = candidates)
}
