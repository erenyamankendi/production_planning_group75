# Added by Group 75: CORELAP placement order from a relationship chart, with the course values.
fl_closeness_values <- c(A = 6, E = 5, I = 4, O = 3, U = 2, X = 1)
fl_adjacency_values <- c(A = 64, E = 16, I = 4, O = 1, U = 0, X = -1024)

# Each pair may be entered on one side of the diagonal or on both. An Area column is optional.
fl_relations <- function(table) {
  departments <- trimws(table[[1L]])
  if (any(!nzchar(departments)) || anyDuplicated(departments)) stop("Relationship chart: give every row a distinct name.", call. = FALSE)
  is_area <- tolower(names(table)) == "area"
  area <- NULL
  if (any(is_area)) {
    area <- facility_numeric(table[[which(is_area)[1L]]], "Relationship chart (Area)")
    if (any(area <= 0)) stop("Relationship chart: areas must be positive.", call. = FALSE)
  }
  cells <- table[-1L][!is_area[-1L]]
  if (length(departments) < 2L || !setequal(names(cells), departments))
    stop("Relationship chart: use the same department names in the rows and in the columns.", call. = FALSE)
  letters <- toupper(trimws(as.matrix(cells[departments])))
  letters[letters == "-"] <- ""
  dimnames(letters) <- list(departments, departments)
  for (i in seq_along(departments)) for (j in seq_len(i - 1L)) {
    pair <- unique(c(letters[i, j], letters[j, i]))
    pair <- pair[nzchar(pair)]
    where <- paste(departments[j], "and", departments[i])
    if (!length(pair)) stop(sprintf("Relationship chart: enter a letter for %s.", where), call. = FALSE)
    if (length(pair) > 1L) stop(sprintf("Relationship chart: %s have two different letters (%s).", where, paste(pair, collapse = ", ")), call. = FALSE)
    if (!pair %in% names(fl_closeness_values)) stop(sprintf("Relationship chart: '%s' for %s is not one of A, E, I, O, U, X.", pair, where), call. = FALSE)
    letters[i, j] <- letters[j, i] <- pair
  }
  diag(letters) <- ""
  list(letters = letters, area = area)
}

fl_corelap <- function(letters, area = NULL) {
  departments <- rownames(letters)
  n <- length(departments)
  value <- matrix(0, n, n)
  value[nzchar(letters)] <- fl_closeness_values[letters[nzchar(letters)]]
  tcr <- rowSums(value)
  size <- if (is.null(area)) rep(0, n) else area
  # Highest score first, then the larger area, then the order of the table.
  best <- function(rows, ...) rows[do.call(order, c(lapply(list(...), function(x) -x[rows]), list(rows)))][1L]
  placed <- best(seq_len(n), tcr, size)
  steps <- data.frame(Step = 1L, Department = departments[placed], TCR = tcr[placed], Reason = "Highest TCR", stringsAsFactors = FALSE)
  while (length(placed) < n) {
    left <- setdiff(seq_len(n), placed)
    strongest <- vapply(seq_len(n), function(i) max(value[i, placed]), numeric(1))
    chosen <- best(left, strongest, tcr, size)
    partner <- placed[which.max(value[chosen, placed])]
    placed <- c(placed, chosen)
    steps[length(placed), ] <- list(length(placed), departments[chosen], tcr[chosen],
      sprintf("%s with %s", letters[chosen, partner], departments[partner]))
  }
  # Each department is a square with its own area (equal squares without areas). It takes the free place
  # with the highest placing rating: the sum of its closeness values with the departments it shares a wall with.
  side <- if (is.null(area)) rep(1, n) else sqrt(area / mean(area))
  names(side) <- departments
  spot <- matrix(NA_real_, n, 2L, dimnames = list(departments, c("x", "y")))
  spot[placed[1L], ] <- 0
  for (k in seq_len(n)[-1L]) {
    done <- placed[seq_len(k - 1L)]
    new <- placed[k]
    edges <- function(axis) unique(round(unlist(lapply(done, function(i)
      spot[i, axis] + c(1, 1, -1, -1) * side[i] / 2 + c(1, -1, 1, -1) * side[new] / 2)), 12))
    free <- as.matrix(expand.grid(x = edges(1L), y = edges(2L)))
    wall <- vapply(done, function(i) fl_wall(free[, 1L] - spot[i, 1L], free[, 2L] - spot[i, 2L], side[i], side[new]), numeric(nrow(free)))
    wall <- matrix(wall, nrow(free))
    open <- rowSums(wall < 0) == 0 & rowSums(wall > 0) > 0
    free <- free[open, , drop = FALSE]; wall <- wall[open, , drop = FALSE]
    rating <- as.vector((wall > 0) %*% value[new, done])
    # Equal ratings: the longer shared wall, which keeps the layout compact.
    length <- round(rowSums(wall), 9)
    spot[new, ] <- free[order(-rating, -length)[1L], ]
  }
  list(tcr = data.frame(Department = departments, TCR = tcr, stringsAsFactors = FALSE), steps = steps, order = departments[placed],
       positions = spot, side = side)
}

# Length of the wall that two squares share: 0 when they are apart or meet at a corner, -1 when they overlap.
fl_wall <- function(dx, dy, side_a, side_b) {
  reach <- (side_a + side_b) / 2
  gap_x <- abs(dx) - reach
  gap_y <- abs(dy) - reach
  near <- 1e-9
  common <- function(gap) pmin(-gap, side_a, side_b)
  ifelse(gap_x < -near & gap_y < -near, -1,
    ifelse(abs(gap_x) <= near & gap_y < -near, common(gap_y), ifelse(abs(gap_y) <= near & gap_x < -near, common(gap_x), 0)))
}

# Score of a drawing: the sum over pairs that share a wall.
fl_adjacency <- function(letters, positions, side = NULL) {
  departments <- rownames(letters)
  positions <- positions[departments, , drop = FALSE]
  side <- if (is.null(side)) rep(1, length(departments)) else side[departments]
  pairs <- utils::combn(length(departments), 2L)
  touch <- fl_wall(positions[pairs[1L, ], 1L] - positions[pairs[2L, ], 1L], positions[pairs[1L, ], 2L] - positions[pairs[2L, ], 2L],
                   side[pairs[1L, ]], side[pairs[2L, ]]) > 0
  a <- pairs[1L, touch]; b <- pairs[2L, touch]
  rating <- letters[cbind(a, b)]
  table <- data.frame(First = departments[a], Second = departments[b], Pair = paste(departments[a], "-", departments[b]), Rating = rating,
                      Score = unname(fl_adjacency_values[rating]), stringsAsFactors = FALSE)
  list(pairs = table, score = sum(table$Score))
}

# Flow x rectilinear distance of one arrangement.
fl_flow_cost <- function(flow, centroids) {
  centroids <- centroids[rownames(flow), , drop = FALSE]
  sum(flow * (abs(outer(centroids[, 1L], centroids[, 1L], "-")) + abs(outer(centroids[, 2L], centroids[, 2L], "-"))))
}
