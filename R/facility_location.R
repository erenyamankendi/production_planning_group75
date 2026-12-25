facility_location_ui <- function(id) {
  ns <- shiny::NS(id)
  factors <- data.frame(Factor = c("Workforce", "Suppliers", "Transport"),
    Weight = c(0.4, 0.35, 0.25), North = c(8, 7, 9), South = c(7, 9, 8))
  costs <- data.frame(Site = c("North", "South", "West"), Fixed = c(30000, 50000, 75000),
    Variable = c(12, 8, 5))
  points <- data.frame(Name = c("Depot A", "Depot B", "Depot C", "Depot D"),
    X = c(0, 8, 6, 2), Y = c(0, 2, 8, 6), Load = c(20, 30, 25, 15))
  candidates <- data.frame(Name = c("North", "South", "West"), X = c(4, 6, 2), Y = c(5, 3, 4))

  shiny::tagList(
    shiny::h3("Facility Location"),
    shiny::selectInput(ns("method"), "Location method", width = "100%",
      choices = c("Weighted factor rating and break-even" = "rating",
        "Load-distance and centre of gravity" = "load", "Single new facility" = "single")),
    shiny::conditionalPanel("input.method === 'rating'", ns = ns,
      shiny::tabsetPanel(id = ns("economic_view"),
        shiny::tabPanel("Weighted factor rating", value = "rating",
          shiny::fluidRow(
            shiny::column(5, shiny::h4("Factors and scores"),
              facility_table_input(ns("factors"), "Factor rating inputs", factors,
                help = paste("Add one row per factor and one score column per site.",
                  "Use a common score scale where higher is better. Weights that sum to 1 give a weighted average."),
                grow_columns = TRUE)),
            shiny::column(7, shiny::h4("Site ranking"),
              shiny::uiOutput(ns("rating_summary")), DT::DTOutput(ns("ranking"))))),
        shiny::tabPanel("Break-even", value = "break_even",
          shiny::fluidRow(
            shiny::column(5, shiny::h4("Site costs"),
              facility_table_input(ns("costs"), "Fixed and variable costs", costs,
                help = "Enter a fixed cost and a variable cost per unit for each site, all in the same currency."),
              shiny::numericInput(ns("volume"), "Production volume (units)", 6000, min = 0),
              shiny::numericInput(ns("price"), "Selling price per unit (optional, for profit)", NA_real_, min = 0)),
            shiny::column(7, shiny::h4("Costs at the selected volume"),
              shiny::uiOutput(ns("cheapest")), DT::DTOutput(ns("site_costs")),
              shiny::h4("Total cost by volume"), shiny::plotOutput(ns("cost_plot"), height = "310px"),
              shiny::h4("Cheapest site by volume range"), DT::DTOutput(ns("ranges")),
              shiny::h4("Pairwise crossover volumes"), DT::DTOutput(ns("crossovers"))))))),
    shiny::conditionalPanel("input.method === 'load' || input.method === 'single'", ns = ns,
      shiny::fluidRow(
        shiny::column(5, shiny::h4("Existing points"),
          facility_table_input(ns("points"), "Coordinates and loads", points,
            help = "Use the same coordinate units on both axes. These points are shared by the two distance methods."),
          shiny::conditionalPanel("input.method === 'load'", ns = ns,
            shiny::h4("Candidate sites"),
            facility_table_input(ns("candidates"), "Candidate coordinates", candidates),
            shiny::radioButtons(ns("metric"), "Distance measure",
              choices = c("Rectilinear" = "rectilinear", "Euclidean" = "euclidean"), inline = TRUE))),
        shiny::column(7,
          shiny::conditionalPanel("input.method === 'load'", ns = ns,
            shiny::h4("Centre of gravity"), shiny::uiOutput(ns("gravity")),
            shiny::h4("Candidate load-distance scores"),
            shiny::p("Lower scores indicate less load-weighted travel."),
            shiny::uiOutput(ns("candidate_status")), DT::DTOutput(ns("scores"))),
          shiny::conditionalPanel("input.method === 'single'", ns = ns,
            shiny::h4("Rectilinear minisum"), shiny::uiOutput(ns("median")),
            shiny::fluidRow(
              shiny::column(6, shiny::h5("Sorted x coordinates"), DT::DTOutput(ns("sorted_x"))),
              shiny::column(6, shiny::h5("Sorted y coordinates"), DT::DTOutput(ns("sorted_y")))),
            shiny::h4("Euclidean minisum"), shiny::uiOutput(ns("euclidean")),
            shiny::h5("Weiszfeld iterations"), DT::DTOutput(ns("iterations")))))))
}

# Include the production volume and all non-negative intersections in the plot.
loc_break_even_plot <- function(result, volume) {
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
    ggplot2::labs(x = "Production volume (units)", y = "Total cost", colour = "Site") +
    ggplot2::theme_minimal() + ggplot2::theme(legend.position = "bottom")
}

facility_location_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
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
    load_distance <- shiny::reactive(tryCatch({
      candidates <- read_coords(input$candidates, "Candidate sites", c("name", "x", "y"))
      loc_load_distance(points(), candidates, input$metric)
    }, error = identity))
    single <- shiny::reactive(tryCatch(loc_single_facility(points()), error = identity))

    number <- function(x) format(x, digits = 8, trim = TRUE, big.mark = ",")
    plain <- function(x) format(x, digits = 8, trim = TRUE)
    coordinate <- function(x, y) sprintf("(%s, %s)", plain(x), plain(y))
    report <- function(result, message) {
      if (inherits(result, "error")) return(shiny::div(class = "alert alert-warning", conditionMessage(result)))
      shiny::p(class = "pp-hint", message)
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
    output$cheapest <- shiny::renderUI({
      result <- break_even()
      report(result, {
        lowest <- min(result$costs$total_cost)
        price <- input$price
        profit <- if (is.numeric(price) && length(price) == 1L && is.finite(price) && price >= 0)
          sprintf(" Profit at a price of %s: %s x %s - %s = %s.", number(price), number(price), number(input$volume),
                  number(lowest), number(price * input$volume - lowest)) else ""
        sprintf("At %s units, the lowest total cost is %s (%s).%s", number(input$volume), number(lowest),
                paste(result$cheapest, collapse = ", "), profit)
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
    output$cost_plot <- shiny::renderPlot(loc_break_even_plot(available(break_even()), input$volume),
      alt = "Site total cost lines by production volume, with markers at the selected volume.")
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
      report(centre, paste("Load-weighted centre", coordinate(centre["x"], centre["y"])))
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
      report(result, {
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
      shiny::p(class = "pp-hint", sprintf("%s at %s with a load-distance of %s. Iteration 0 starts at the centre of gravity %s.",
        fit$status, coordinate(fit$x, fit$y), number(fit$cost), coordinate(result$gravity["x"], result$gravity["y"])))
    })
    output$iterations <- DT::renderDT({
      rows <- available(single())$euclidean$iterations
      table_output(rows[c("iteration", "x", "y", "cost", "step", "update")],
        c("Iteration", "X", "Y", "Load-distance", "Step distance", "Update"))
    }, server = FALSE)

    list(rating = rating, break_even = break_even, gravity = gravity, load_distance = load_distance, single = single)
  })
}
