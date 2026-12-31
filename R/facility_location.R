facility_location_ui <- function(id) {
  ns <- shiny::NS(id)
  factors <- data.frame(Factor = c("Workforce", "Suppliers", "Transport"),
    Weight = c(0.4, 0.35, 0.25), North = c(8, 7, 9), South = c(7, 9, 8))
  costs <- data.frame(Site = c("North", "South", "West"), Fixed = c(30000, 50000, 75000),
    Variable = c(12, 8, 5))
  points <- data.frame(Name = c("Depot A", "Depot B", "Depot C", "Depot D"),
    X = c(0, 8, 6, 2), Y = c(0, 2, 8, 6), Load = c(20, 30, 25, 15))
  candidates <- data.frame(Name = c("North", "South", "West"), X = c(4, 6, 2), Y = c(5, 3, 4))

  show_in <- function(condition, ...) shiny::conditionalPanel(condition, ns = ns, ...)
  panel <- function(...) shiny::div(class = "pp-panel", ...)
  shiny::tagList(
    shiny::h3("Facility Location"),
    facility_source_ui(ns, facility_location_tables),
    shiny::tabsetPanel(id = ns("method"),
      shiny::tabPanel("Factor rating", value = "rating"), shiny::tabPanel("Break-even", value = "break_even"),
      shiny::tabPanel(shiny::span(title = "Load-distance and centre of gravity", "Load-distance and gravity"), value = "load"), shiny::tabPanel("Single new facility", value = "single")),
    show_in("input.method === 'rating'", shiny::div(class = "pp-pair",
      panel(facility_table_input(ns("factors"), "Factors, weights and scores", factors, row = "factor", column = "site", locked = 2L,
        help = "One score column per site, higher is better. Weights that sum to 1 give a weighted average.")),
      panel(shiny::uiOutput(ns("rating_summary")), DT::DTOutput(ns("ranking")),
        shiny::uiOutput(ns("weighted_title")), DT::DTOutput(ns("weighted"))))),
    show_in("input.method === 'break_even'",
      shiny::div(class = "pp-pair",
        panel(facility_table_input(ns("costs"), "Fixed and variable costs", costs, row = "site", help = "Variable cost is per unit. Use one currency for all sites."),
          shiny::div(class = "pp-grid",
            shiny::numericInput(ns("volume"), "Production volume (units)", 6000, min = 0),
            shiny::numericInput(ns("price"), "Selling price per unit (optional, for profit)", NA_real_, min = 0))),
        panel(shiny::uiOutput(ns("cheapest")), pp_chart_ui(ns, "cost_plot", "310px"))),
      shiny::div(class = "pp-pair",
        panel(shiny::h4("Cheapest site by volume range"), DT::DTOutput(ns("ranges"))),
        panel(shiny::h4("Crossover volumes"), DT::DTOutput(ns("crossovers")))),
      panel(shiny::h4("Costs at the selected volume"), DT::DTOutput(ns("site_costs")))),
    # The same existing points serve both distance methods, so they are entered once.
    show_in("input.method === 'load' || input.method === 'single'",
      shiny::div(class = "pp-pair",
        panel(facility_table_input(ns("points"), "Existing points", points, row = "point",
            help = "Use the same unit on both axes. Used by both distance methods."),
          show_in("input.method === 'load'",
            facility_table_input(ns("candidates"), "Candidate sites", candidates, row = "candidate site"),
            shiny::radioButtons(ns("metric"), "Distance measure",
              choices = c("Rectilinear" = "rectilinear", "Euclidean" = "euclidean"), inline = TRUE))),
        shiny::div(
          show_in("input.method === 'load'", panel(
            shiny::uiOutput(ns("load_summary")), shiny::uiOutput(ns("candidate_status")), DT::DTOutput(ns("scores")),
            shiny::uiOutput(ns("best_possible")), shiny::uiOutput(ns("gravity")))),
          panel(shiny::h4("Map", pp_extra_mark()), pp_chart_ui(ns, "map", "360px")))),
      show_in("input.method === 'single'", shiny::div(class = "pp-pair",
        panel(shiny::h4("Rectilinear minisum"), shiny::uiOutput(ns("median")),
          shiny::h5("Sorted x coordinates"), DT::DTOutput(ns("sorted_x")),
          shiny::h5("Sorted y coordinates"), DT::DTOutput(ns("sorted_y"))),
        panel(shiny::h4("Euclidean minisum"), shiny::uiOutput(ns("euclidean")),
          shiny::h5("Weiszfeld iterations"), DT::DTOutput(ns("iterations")))))))
}

# Points, candidates and solutions on one map. The rectilinear optimum can be a point, a line or an area.
loc_map_data <- function(points, gravity, single, candidates = NULL, solutions = TRUE) {
  rows <- data.frame(Name = points$name, x = points$x, y = points$y, Load = points$load, Type = "Existing point", stringsAsFactors = FALSE)
  add <- function(name, x, y, type) rows <<- rbind(rows, data.frame(Name = name, x = x, y = y, Load = NA_real_, Type = type, stringsAsFactors = FALSE))
  if (!is.null(candidates)) add(candidates$name, candidates$x, candidates$y, "Candidate site")
  if (!is.null(gravity)) add("Centre of gravity", gravity[["x"]], gravity[["y"]], "Centre of gravity")
  if (solutions && !is.null(single)) {
    add("Best rectilinear", mean(single$rectilinear$x_range), mean(single$rectilinear$y_range), "Best rectilinear")
    add("Best Euclidean", single$euclidean$x, single$euclidean$y, "Best Euclidean")
  }
  rows
}

loc_map_plot <- function(rows, single, solutions, size = 12) {
  types <- c("Existing point", "Candidate site", "Centre of gravity", "Best rectilinear", "Best Euclidean")
  rows$Type <- factor(rows$Type, levels = types[types %in% rows$Type])
  existing <- rows[rows$Type == "Existing point", , drop = FALSE]
  named <- rows[rows$Type %in% types[1:2], , drop = FALSE]
  named$Label <- ifelse(is.na(named$Load), named$Name, sprintf("%s (%s)", named$Name, format(named$Load, trim = TRUE, drop0trailing = TRUE)))
  colours <- stats::setNames(c("#24384b", "#B35806", "#5AAE61", "#2166AC", "#8E5BA6"), types)
  shapes <- stats::setNames(c(16, 15, 3, 18, 17), types)
  spread <- function(values) diff(range(values))
  plot <- ggplot2::ggplot(rows, ggplot2::aes(x, y))
  if (solutions && !is.null(single)) {
    area <- single$rectilinear
    if (diff(area$x_range) > 0 || diff(area$y_range) > 0) plot <- plot + ggplot2::annotate("rect", xmin = area$x_range[1L], xmax = area$x_range[2L],
      ymin = area$y_range[1L], ymax = area$y_range[2L], fill = "#2166AC", colour = "#2166AC", alpha = 0.18, linewidth = 1.2)
  }
  plot <- plot + ggplot2::geom_point(data = existing, ggplot2::aes(size = Load, colour = Type, shape = Type), alpha = 0.75) +
    ggplot2::geom_point(data = rows[rows$Type != "Existing point", , drop = FALSE], ggplot2::aes(colour = Type, shape = Type), size = 4.5, stroke = 1.6) +
    ggplot2::geom_text(data = named, ggplot2::aes(label = Label), vjust = -1.5, size = size / 3.1, colour = "#24384b") +
    ggplot2::scale_size_area(max_size = 10, guide = "none") + ggplot2::scale_colour_manual(values = colours) +
    ggplot2::scale_shape_manual(values = shapes) + ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.15)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.15)) + ggplot2::labs(x = "X", y = "Y", colour = NULL, shape = NULL) +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(size = 4), nrow = 1L)) +
    ggplot2::theme_minimal(base_size = size) + ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank())
  # One unit has the same length on both axes unless the map would become a thin strip.
  # Names of points at the edge may continue into the margin.
  equal <- spread(rows$x) > 0 && spread(rows$y) > 0 && abs(log(spread(rows$x) / spread(rows$y))) < log(3)
  plot + if (equal) ggplot2::coord_equal(clip = "off") else ggplot2::coord_cartesian(clip = "off")
}

# Include the production volume and all non-negative intersections in the plot.
loc_break_even_plot <- function(result, volume, size = 12) {
  crossings <- result$crossovers
  visible <- crossings$volume[crossings$status == "crossing" & is.finite(crossings$volume)]
  right <- max(c(0, visible, volume))
  if (right == 0) right <- 1
  costs <- result$costs
  end_cost <- costs$fixed + right * costs$variable
  shiny::validate(shiny::need(all(is.finite(end_cost)), "Total costs exceed the available plotting range."))
  lines <- data.frame(site = rep(costs$site, each = 2L),
    volume = rep(c(0, right), nrow(costs)), total = as.vector(rbind(costs$fixed, end_cost)))
  chosen <- data.frame(site = costs$site, volume = volume, total = costs$total_cost)
  ggplot2::ggplot(lines, ggplot2::aes(x = volume, y = total, colour = site)) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_vline(xintercept = volume, colour = "grey40", linetype = "dashed") +
    ggplot2::geom_point(data = chosen, size = 2.3) +
    ggplot2::scale_x_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)) +
    ggplot2::scale_y_continuous(labels = function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)) +
    ggplot2::labs(x = "Production volume (units)", y = "Total cost", colour = "Site") +
    ggplot2::theme_minimal(base_size = size) + ggplot2::theme(legend.position = "top")
}

facility_location_server <- function(id, library = NULL, reset = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    facility_source_server(input, output, session, library, "facility_location", facility_location_tables, reset)
    rating <- shiny::reactive(tryCatch({
      table <- facility_read_table(input$factors, "Factor rating")
      keys <- facility_columns(table, c("Factor", "Weight"), "Factor rating")
      score_cols <- !tolower(trimws(names(table))) %in% c("factor", "weight")
      if (!any(score_cols)) stop("Add a score column with the name of each candidate site.", call. = FALSE)
      scores <- table[score_cols]
      for (site in names(scores)) scores[[site]] <- facility_numeric(scores[[site]], paste("Scores for", site))
      loc_factor_rating(keys$Factor, facility_numeric(keys$Weight, "Factor weights"), as.matrix(scores))
    }, error = identity))

    break_even <- shiny::reactive(tryCatch({
      cost <- facility_columns(facility_read_table(input$costs, "Site costs"),
        c("site", "fixed", "variable"), "Site costs")
      loc_break_even(cost$site, facility_numeric(cost$fixed, "Fixed costs"),
        facility_numeric(cost$variable, "Variable costs"), input$volume)
    }, error = identity))

    read_coords <- function(raw, label, columns) {
      coords <- facility_columns(facility_read_table(raw, label), columns, label)
      for (key in setdiff(columns, "name")) {
        coords[[key]] <- facility_numeric(coords[[key]], paste(label, key))
      }
      coords
    }
    points <- shiny::reactive(loc_points(read_coords(input$points, "Existing points", c("name", "x", "y", "load"))))
    gravity <- shiny::reactive(tryCatch({
      existing <- points()
      loc_gravity(existing[existing$load > 0, , drop = FALSE])
    }, error = identity))
    candidate_sites <- shiny::reactive(loc_points(read_coords(input$candidates, "Candidate sites", c("name", "x", "y")), with_load = FALSE))
    load_distance <- shiny::reactive(tryCatch({
      loc_load_distance(points(), candidate_sites(), input$metric)
    }, error = identity))
    single <- shiny::reactive(tryCatch(loc_single_facility(points()), error = identity))

    number <- function(x) format(x, digits = 8, trim = TRUE, big.mark = ",", scientific = FALSE)
    plain <- function(x) format(x, digits = 8, trim = TRUE, scientific = FALSE)
    coordinate <- function(x, y) sprintf("(%s, %s)", plain(x), plain(y))
    report <- function(result, message) {
      if (inherits(result, "error")) return(shiny::div(class = "alert alert-warning", conditionMessage(result)))
      shiny::div(class = "pp-answer-main pp-lead", message)
    }
    available <- function(result) {
      shiny::req(!inherits(result, "error"))
      result
    }
    table_output <- function(data, labels) {
      names(data) <- labels
      ap_results_datatable(data)
    }
    output$rating_summary <- shiny::renderUI({
      result <- rating()
      report(result, {
        best <- result$ranking[result$ranking$rank == 1, , drop = FALSE]
        sprintf("Highest weighted score %s (%s).", number(best$weighted_score[1]), paste(best$site, collapse = ", "))
      })
    })
    output$ranking <- DT::renderDT({
      ranking <- available(rating())$ranking
      table_output(ranking[c("rank", "site", "weighted_score")], c("Rank", "Site", "Weighted score"))
    }, server = FALSE)
    output$weighted_title <- shiny::renderUI({ available(rating()); shiny::h4("Weight x score", class = "pp-gap") })
    output$weighted <- DT::renderDT({
      part <- available(rating())$contributions
      table_output(data.frame(rownames(part), part, check.names = FALSE), c("Factor", colnames(part)))
    }, server = FALSE)
    output$cheapest <- shiny::renderUI({
      result <- break_even()
      report(result, {
        lowest <- min(result$costs$total_cost)
        price <- input$price
        profit <- if (is.numeric(price) && length(price) == 1L && is.finite(price) && price >= 0)
          sprintf(" %s at a price of %s: %s x %s - %s = %s.", if (price * input$volume < lowest) "Loss" else "Profit", number(price), number(price), number(input$volume),
                  number(lowest), number(price * input$volume - lowest)) else ""
        shiny::tagList(sprintf("At %s units, the lowest total cost is %s (%s).", number(input$volume), number(lowest),
          paste(result$cheapest, collapse = ", ")), if (nzchar(profit)) shiny::div(class = "pp-answer-note", trimws(profit)))
      })
    })
    output$ranges <- DT::renderDT({
      ranges <- available(break_even())$ranges
      from <- ap_format_number(ranges$from)
      span <- ifelse(is.finite(ranges$to), paste(from, "to", ap_format_number(ranges$to)), paste(from, "and above"))
      table_output(data.frame(span, ranges$site), c("Volume range", "Cheapest site"))
    }, server = FALSE)
    output$site_costs <- DT::renderDT({
      costs <- available(break_even())$costs
      table_output(costs[c("site", "fixed", "variable", "total_cost")],
        c("Site", "Fixed cost", "Cost per unit", "Total cost"))
    }, server = FALSE)
    pp_chart_server(input, output, session, "cost_plot", "Total cost by volume",
      function(size) loc_break_even_plot(available(break_even()), input$volume, size), function(x, panel) {
        costs <- available(break_even())$costs
        x <- max(0, round(x))
        total <- costs$fixed + costs$variable * x
        list(x = x, lines = c(Volume = number(x), stats::setNames(pp_tip_number(total), costs$site)[order(total)]))
      })
    output$crossovers <- DT::renderDT({
      pairs <- available(break_even())$crossovers
      statuses <- c(crossing = "Equal costs at this volume", "negative volume" = "Outside non-negative volumes",
        parallel = "Parallel lines", identical = "Equal costs at all volumes")
      pairs$status <- unname(statuses[pairs$status])
      table_output(pairs[c("site_a", "site_b", "volume", "status")],
        c("First site", "Second site", "Volume", "Interpretation"))
    }, server = FALSE)
    output$gravity <- shiny::renderUI({
      centre <- gravity()
      if (inherits(centre, "error")) return(report(centre))
      shiny::p(shiny::strong("Centre of gravity: "), coordinate(signif(centre["x"], 5), signif(centre["y"], 5)))
    })
    output$load_summary <- shiny::renderUI({
      result <- load_distance()
      if (inherits(result, "error") || inherits(gravity(), "error")) return(NULL)
      best <- result$scores[result$scores$rank == 1, , drop = FALSE]
      report(result, sprintf("Lowest load-distance score %s (%s)", number(best$score[1L]), paste(best$site, collapse = ", ")))
    })
    # Added by Group 75: how far the best candidate is from the best point of the map.
    output$best_possible <- shiny::renderUI({
      shiny::req(identical(input$metric, "rectilinear"))
      best <- available(load_distance())$scores[1L, ]
      fit <- available(single())$rectilinear
      above <- best$score / fit$cost - 1
      shiny::div(class = "pp-gap", shiny::strong("Best possible point: "), sprintf("%s, score %s. %s", coordinate(fit$x, fit$y), number(fit$cost),
        if (loc_equal(best$score, fit$cost)) sprintf("%s is as good.", best$site) else if (!is.finite(above)) "" else
          sprintf("%s is %s%% above it.", best$site, format(round(100 * above, 1), trim = TRUE))), pp_extra_mark(),
        pp_help("The weighted median rule of Single new facility gives this point."))
    })
    map <- shiny::reactive({
      existing <- tryCatch(points(), error = function(e) NULL)
      shiny::validate(shiny::need(!is.null(existing), "Complete the existing points to see the map."))
      fit <- single(); centre <- gravity()
      load_view <- identical(input$method, "load")
      clean <- function(value) if (inherits(value, "error")) NULL else value
      list(rows = loc_map_data(existing, clean(centre), clean(fit), if (load_view) tryCatch(candidate_sites(), error = function(e) NULL), !load_view),
        single = clean(fit), solutions = !load_view)
    })
    pp_chart_server(input, output, session, "map", "Map", function(size) loc_map_plot(map()$rows, map()$single, map()$solutions, size),
      function(x, panel, y) {
        rows <- map()$rows
        i <- which.min((rows$x - x)^2 + (rows$y - y)^2)
        list(x = rows$x[i], guide = FALSE, lines = c(Name = rows$Name[i], "X, Y" = paste(plain(signif(rows$x[i], 5)), plain(signif(rows$y[i], 5)), sep = ", "),
          Load = if (is.finite(rows$Load[i])) plain(rows$Load[i])))
      })
    output$candidate_status <- shiny::renderUI({
      available(gravity())
      result <- load_distance()
      if (inherits(result, "error")) shiny::div(class = "alert alert-warning", conditionMessage(result))
    })
    output$scores <- DT::renderDT({
      scores <- available(load_distance())$scores
      table_output(scores[c("rank", "site", "score")], c("Rank", "Site", "Load-distance score"))
    }, server = FALSE)
    output$median <- shiny::renderUI({
      result <- single()
      if (inherits(result, "error")) return(report(result))
      shiny::p({
        fit <- result$rectilinear
        interval <- function(range) {
          if (range[1] == range[2]) return(number(range[1]))
          sprintf("[%s, %s]", number(range[1]), number(range[2]))
        }
        single_point <- fit$x_range[1] == fit$x_range[2] && fit$y_range[1] == fit$y_range[2]
        sprintf("The optimum %s x = %s and y = %s. The minimum load-distance is %s. Half the total load is %s.",
          if (single_point) "is at" else "spans", interval(fit$x_range), interval(fit$y_range), number(fit$cost), number(sum(fit$x_table$weight) / 2))
      })
    })
    sorted_table <- function(axis) {
      rows <- available(single())$rectilinear[[paste0(axis, "_table")]]
      table_output(rows[c("point", "coordinate", "weight", "cumulative_weight")],
        c("Point", toupper(axis), "Load", "Cumulative load"))
    }
    output$sorted_x <- DT::renderDT(sorted_table("x"), server = FALSE)
    output$sorted_y <- DT::renderDT(sorted_table("y"), server = FALSE)
    output$euclidean <- shiny::renderUI({
      result <- available(single())
      fit <- result$euclidean
      shiny::p(sprintf("%s at %s with a load-distance of %s. Iteration 0 starts at the centre of gravity %s.",
        fit$status, coordinate(signif(fit$x, 5), signif(fit$y, 5)), number(fit$cost), coordinate(signif(result$gravity["x"], 5), signif(result$gravity["y"], 5))))
    })
    output$iterations <- DT::renderDT({
      rows <- available(single())$euclidean$iterations
      table_output(rows[c("iteration", "x", "y", "cost", "step", "update")],
        c("Iteration", "X", "Y", "Load-distance", "Step distance", "Update"))
    }, server = FALSE)

    list(rating = rating, break_even = break_even, gravity = gravity, load_distance = load_distance, single = single)
  })
}
