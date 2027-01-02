facility_layout_ui <- function(id) {
  ns <- shiny::NS(id)
  departments <- c("Receiving", "Machining", "Assembly", "Shipping")
  trips <- data.frame(
    Department = departments,
    Receiving = c(0, 2, 0, 0), Machining = c(40, 0, 3, 0),
    Assembly = c(2, 26, 0, 1), Shipping = c(0, 5, 32, 0)
  )
  distances <- data.frame(
    Department = departments,
    Receiving = c(0, 30, 10, 10), Machining = c(30, 0, 20, 20),
    Assembly = c(10, 20, 0, 20), Shipping = c(10, 20, 20, 0)
  )
  centroids <- data.frame(Department = departments, X = c(0, 20, 0, 10), Y = c(0, 10, 10, 0))
  costs <- data.frame(
    Machine = c("Lathe", "Mill", "Press"), Bay_A = c(9, 6, 5),
    Bay_B = c(2, 4, "M"), Bay_C = c("M", 3, 1), Bay_D = c(8, 7, 8)
  )
  relations <- data.frame(Department = c("Receiving", "Machining", "Welding", "Painting", "Shipping"),
    Receiving = "", Machining = c("E", "", "", "", ""), Welding = c("O", "A", "", "", ""),
    Painting = c("U", "U", "X", "", ""), Shipping = c("I", "O", "U", "E", ""))
  show_in <- function(condition, ...) shiny::conditionalPanel(condition, ns = ns, ...)
  method_tab <- function(value, title) shiny::tabPanel(title, value = value)
  shiny::tagList(
    shiny::h3("Facility Layout"),
    facility_source_ui(ns, facility_layout_tables),
    shiny::tabsetPanel(id = ns("method"),
      method_tab("from_to", "From-to chart"), method_tab("assignment", "Assignment model"),
      method_tab("craft", "Pairwise exchange (CRAFT)"), method_tab("corelap", shiny::tagList("CORELAP", pp_extra_mark()))),

    # The same trips serve the first and the third method, so they are entered once.
    show_in("input.method === 'from_to' || input.method === 'craft'",
      shiny::div(class = "pp-pair",
        shiny::div(class = "pp-panel",
          facility_table_input(ns("trips"), "Trips between departments", trips,
            row = "department", square = TRUE, group = ns("departments"), fill = "0", blank = "all",
            help = paste("Rows are origins, columns are destinations. Used by the From-to chart and CRAFT.",
              "A department added, renamed or deleted here changes in the distances and coordinates too."))),
        shiny::div(class = "pp-panel",
          show_in("input.method === 'from_to'",
            shiny::radioButtons(ns("distance_source"), "Distances", inline = TRUE,
              c("Enter a table" = "table", "Rectilinear, from the coordinates" = "coordinates"))),
          show_in("input.method === 'from_to' && input.distance_source === 'table'",
            facility_table_input(ns("distances"), "Distance between departments", distances,
              row = "department", square = TRUE, group = ns("departments"), blank = "diagonal")),
          show_in("input.method === 'craft' || input.distance_source === 'coordinates'",
            facility_table_input(ns("centroids"), "Coordinates of the department centres", centroids,
              row = "department", group = ns("departments"))),
          show_in("input.method === 'from_to'",
            shiny::numericInput(ns("unit_cost"), "Cost per trip per unit of distance", value = 1, min = 0))))),

    show_in("input.method === 'from_to'", shiny::div(class = "pp-panel", shiny::uiOutput(ns("from_result")))),
    show_in("input.method === 'assignment'", shiny::div(class = "pp-pair",
      shiny::div(class = "pp-panel", facility_table_input(ns("costs"), "Cost by machine and location", costs,
        help = "One row per machine, one column per location. Enter M when a machine cannot go to a location.",
        row = "machine", column = "location", allow = "M")),
      shiny::div(class = "pp-panel", shiny::uiOutput(ns("assignment_result"))))),
    show_in("input.method === 'craft'",
      shiny::div(class = "pp-panel",
        shiny::uiOutput(ns("craft_result")),
        show_in("output.craft_ready === 'yes'",
        pp_chart_ui(ns, "craft_plot", "320px"),
        shiny::p("A thicker line means more trips between two departments. CRAFT tries to bring these departments closer."),
        shiny::h4("Cost of every candidate exchange"),
        shiny::p("The coloured row is the best exchange of its iteration. Its layout starts the next iteration."),
        DT::DTOutput(ns("craft_trace")),
        pp_more("Coordinates before and after", shiny::uiOutput(ns("craft_positions"))))),
      show_in("output.craft_ready === 'yes'", shiny::div(class = "pp-panel", facility_swap_ui(ns, "craft_swap")))),
    show_in("input.method === 'corelap'",
      shiny::div(class = "pp-panel", facility_table_input(ns("relations"), "Relationship chart", relations,
        row = "department", square = TRUE, blank = "all", numbers = FALSE, allow = "A E I O U X", extra = "Area",
        help = "Enter A, E, I, O, U or X once for each pair. The other half can stay empty. The area column is optional. With it, the drawing uses the real sizes.")),
      shiny::div(class = "pp-panel", shiny::uiOutput(ns("corelap_result")),
        shiny::div(class = "pp-pair",
          shiny::div(shiny::h4("Total closeness rating"), shiny::tableOutput(ns("corelap_tcr"))),
          shiny::div(shiny::h4("Placement order"), shiny::tableOutput(ns("corelap_steps"))))),
      shiny::div(class = "pp-panel", facility_swap_ui(ns, "corelap_swap", "Layout"),
        shiny::h4("Departments that touch"), shiny::tableOutput(ns("corelap_pairs"))))
  )
}

# The starting cost and every applied exchange as a row of cards.
facility_step_cards <- function(result, number) {
  applied <- result$candidates[result$candidates$selected, , drop = FALSE]
  card <- function(title, main, cost, note = NULL) shiny::div(class = "pp-step", shiny::span(title), shiny::strong(main),
    shiny::div(class = "pp-step-cost", number(cost)), if (!is.null(note)) shiny::div(class = "pp-step-note", note))
  arrow <- shiny::span(class = "pp-step-arrow", "aria-hidden" = "true", "\u2192")
  shiny::div(class = "pp-steps", card("Start", "First layout", result$initial_cost),
    lapply(seq_len(nrow(applied)), function(i) shiny::tagList(arrow, card(paste("Exchange", i),
      paste(applied$first[i], "\u21c4", applied$second[i]), applied$cost[i], paste("saves", number(applied$saving[i]))))))
}

# A drawing on which two clicked departments change places. The user can compare an own layout with the method.
facility_swap_ui <- function(ns, id, title = "Try your own exchange") shiny::tagList(
  shiny::h4(title, pp_extra_mark()),
  shiny::uiOutput(ns(paste0(id, "_text"))),
  shiny::div(class = "pp-chart", shiny::div(class = "pp-chart-area",
    shiny::plotOutput(ns(id), height = "320px", click = ns(paste0(id, "_click"))))),
  shiny::actionButton(ns(paste0(id, "_back")), "Back to the start", class = "btn-sm"))

# The department whose block holds the clicked point, or NA on empty ground. side is the width that is drawn. A point on a
# shared wall belongs to the department that comes first in the table.
facility_block_at <- function(x, y, positions, side) {
  half <- side[rownames(positions)] / 2
  inside <- abs(positions[, 1L] - x) <= half & abs(positions[, 2L] - y) <= half
  rownames(positions)[which(inside)[1L]]
}

# start() returns the first positions, draw(positions, picked) the plot and describe(positions) the text above it.
# at(positions, x, y) names the clicked department. Without it the nearest centre is used, as the drawing shows labels only.
facility_swap_server <- function(input, output, session, id, start, draw, describe, reset = NULL, refuse = NULL, at = NULL) {
  layout <- shiny::reactiveVal(NULL)
  picked <- shiny::reactiveVal(NULL)
  restart <- function() { layout(tryCatch(start(), error = function(e) NULL)); picked(NULL) }
  shiny::observe({ if (is.function(reset)) reset(); tryCatch(start(), error = function(e) NULL); shiny::isolate(restart()) })
  shiny::observeEvent(input[[paste0(id, "_back")]], restart())
  shiny::observeEvent(input[[paste0(id, "_click")]], {
    click <- input[[paste0(id, "_click")]]
    now <- layout()
    shiny::req(now, click$x, click$y)
    span <- function(range) max(abs(diff(unlist(range))), 1e-9)
    chosen <- if (is.function(at)) at(now, click$x, click$y) else rownames(now)[which.min(
      ((now[, 1L] - click$x) / span(click$domain[c("left", "right")]))^2 + ((now[, 2L] - click$y) / span(click$domain[c("bottom", "top")]))^2)]
    if (is.na(chosen)) return()
    first <- picked()
    if (is.null(first)) return(picked(chosen))
    if (first != chosen) {
      pair <- c(first, chosen)
      reason <- if (is.function(refuse)) refuse(pair)
      if (!is.null(reason)) { picked(NULL); return(shiny::showNotification(reason, type = "warning")) }
      now[pair, ] <- now[rev(pair), ]
      layout(now)
    }
    picked(NULL)
  })
  output[[id]] <- shiny::renderPlot(draw(shiny::req(layout()), picked()))
  output[[paste0(id, "_text")]] <- shiny::renderUI({
    now <- shiny::req(layout())
    shiny::tagList(shiny::p(if (is.null(picked())) "Click two departments to exchange them." else sprintf("%s is chosen. Click the department to exchange it with.", picked())),
      shiny::div(class = "pp-lead", describe(now)))
  })
  layout
}

# Departments as labels, with lines between pairs that exchange trips. A thicker line means more trips.
facility_flow_plot <- function(layouts, flow, size = 12, picked = NULL) {
  both <- flow + t(flow)
  pairs <- which(upper.tri(both) & both > 0, arr.ind = TRUE)
  names <- rownames(flow)
  points <- do.call(rbind, lapply(names(layouts), function(panel) data.frame(Panel = panel, Department = names,
    x = layouts[[panel]][names, 1L], y = layouts[[panel]][names, 2L], stringsAsFactors = FALSE)))
  points$Panel <- factor(points$Panel, levels = names(layouts))
  points$Picked <- points$Department %in% picked
  plot <- ggplot2::ggplot(points, ggplot2::aes(x, y))
  if (nrow(pairs)) {
    lines <- do.call(rbind, lapply(names(layouts), function(panel) data.frame(Panel = panel, Trips = both[pairs],
      x = layouts[[panel]][names[pairs[, 1L]], 1L], y = layouts[[panel]][names[pairs[, 1L]], 2L],
      xend = layouts[[panel]][names[pairs[, 2L]], 1L], yend = layouts[[panel]][names[pairs[, 2L]], 2L])))
    lines$Panel <- factor(lines$Panel, levels = names(layouts))
    plot <- plot + ggplot2::geom_segment(data = lines, ggplot2::aes(xend = xend, yend = yend, linewidth = Trips), colour = "#9db4c4", lineend = "round") +
      ggplot2::scale_linewidth(range = c(0.6, 6), name = "Trips, both directions")
  }
  plot + ggplot2::geom_label(ggplot2::aes(label = Department, fill = Picked), colour = "#24384b", size = size / 2.6, label.padding = ggplot2::unit(0.45, "lines")) +
    ggplot2::scale_fill_manual(values = c("FALSE" = "white", "TRUE" = "#fdf0cf"), guide = "none") +
    ggplot2::facet_wrap(~Panel) + ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.22)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.22)) + ggplot2::labs(x = "X", y = "Y") +
    ggplot2::theme_minimal(base_size = size) + ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank())
}

facility_block_plot <- function(positions, letters, side, area = NULL, picked = NULL) {
  names <- rownames(positions)
  blocks <- data.frame(Department = names, x = positions[, 1L], y = positions[, 2L], side = side[names], Picked = names %in% picked)
  blocks$Label <- if (is.null(area)) names else sprintf("%s\n%s", names, format(area[names], big.mark = ",", trim = TRUE, scientific = FALSE))
  # The letter of each touching pair stands in the middle of the shared wall.
  pairs <- fl_adjacency(letters, positions, side)$pairs
  middle <- function(axis) {
    a <- positions[pairs$First, axis]; b <- positions[pairs$Second, axis]
    ra <- side[pairs$First] / 2; rb <- side[pairs$Second] / 2
    (pmax(a - ra, b - rb) + pmin(a + ra, b + rb)) / 2
  }
  walls <- data.frame(x = middle(1L), y = middle(2L), Rating = pairs$Rating)
  ggplot2::ggplot(blocks, ggplot2::aes(x, y)) +
    ggplot2::geom_tile(ggplot2::aes(fill = Picked, width = side, height = side), colour = "#2f6690", linewidth = 1) +
    ggplot2::geom_text(ggplot2::aes(label = Label), colour = "#24384b", size = 4.4, lineheight = 1) +
    ggplot2::geom_label(data = walls, ggplot2::aes(label = Rating), size = 4, fontface = "bold", fill = "white", colour = "#2f6690") +
    ggplot2::scale_fill_manual(values = c("FALSE" = "#edf3f6", "TRUE" = "#fdf0cf"), guide = "none") +
    ggplot2::coord_equal() + ggplot2::theme_void()
}

# Keep each row and column total beside the corresponding route costs. Use
# semantic headers so users can identify the origin and destination of a cell.
facility_from_chart <- function(result) {
  cost <- result$cost
  tags <- shiny::tags
  number <- function(value) format(value, digits = 10, trim = TRUE, big.mark = ",", scientific = FALSE)
  # The three largest route costs are shaded and the largest one is also bold. Equal costs share the shading.
  positive <- sort(cost[cost > 0], decreasing = TRUE)
  limit <- if (length(positive)) positive[min(3L, length(positive))] * (1 - 1e-12) else Inf
  rows <- lapply(seq_len(nrow(cost)), function(i) {
    cells <- lapply(seq_len(ncol(cost)), function(j) {
      value <- number(cost[i, j])
      if (result$largest[i, j]) {
        tags$td(class = "warning", tags$strong(value), tags$span(class = "sr-only", " (largest cost)"))
      } else if (cost[i, j] >= limit) {
        tags$td(class = "warning", value, tags$span(class = "sr-only", " (among the three largest costs)"))
      } else {
        tags$td(value)
      }
    })
    tags$tr(tags$th(scope = "row", rownames(cost)[i]), cells, tags$td(tags$strong(number(result$row_totals[i]))))
  })
  tags$div(class = "table-responsive",
    tags$table(class = "table table-bordered table-condensed",
      tags$caption("Route cost equals trips times distance times unit cost. The three largest route costs are shaded and the largest one is bold."),
      tags$thead(tags$tr(
        tags$th(scope = "col", "From / To"),
        lapply(colnames(cost), function(label) tags$th(scope = "col", label)),
        tags$th(scope = "col", "Outgoing total")
      )),
      tags$tbody(rows),
      tags$tfoot(tags$tr(
        tags$th(scope = "row", "Incoming total"),
        lapply(result$column_totals, function(value) tags$td(tags$strong(number(value)))),
        tags$td(tags$strong(number(result$total_cost)))
      ))
    )
  )
}

facility_layout_server <- function(id, library = NULL, reset = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    facility_source_server(input, output, session, library, "facility_layout", facility_layout_tables, reset)
    validated <- function(expr) {
      tryCatch(expr, error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e))))
    }
    read_matrix <- function(value, label, allow_m = FALSE, blank = "error") {
      facility_matrix(facility_read_table(value, label), label, allow_m = allow_m, blank = blank)
    }
    trips <- function() read_matrix(input$trips, "Trips", blank = "zero")
    from_to <- shiny::reactive(validated({
      distances <- if (identical(input$distance_source, "coordinates")) {
        points <- start_centroids()
        abs(outer(points[, 1L], points[, 1L], "-")) + abs(outer(points[, 2L], points[, 2L], "-"))
      } else read_matrix(input$distances, "Distances", blank = "diagonal")
      fl_from_to(trips(), distances, input$unit_cost)
    }))
    assignment <- shiny::reactive(validated({
      fl_assignment(read_matrix(input$costs, "Machine costs", allow_m = TRUE))
    }))
    start_centroids <- shiny::reactive({
      table <- facility_columns(facility_read_table(input$centroids, "Coordinates"),
                                c("Department", "X", "Y"), "Coordinates")
      coords <- cbind(X = facility_numeric(table$X, "Coordinates (X)"),
                      Y = facility_numeric(table$Y, "Coordinates (Y)"))
      rownames(coords) <- trimws(table$Department)
      coords
    })
    craft <- shiny::reactive(validated({
      fl_craft(trips(), start_centroids())
    }))

    corelap <- shiny::reactive(validated({
      relations <- fl_relations(facility_read_table(input$relations, "Relationship chart"))
      c(fl_corelap(relations$letters, relations$area), list(letters = relations$letters, area = if (!is.null(relations$area)) stats::setNames(relations$area, rownames(relations$letters))))
    }))

    # Render an invalid input once per method. Its dependent tables disappear
    # immediately and return when the current inputs are valid again.
    output$from_result <- shiny::renderUI({
      result <- from_to()
      shiny::tagList(
        shiny::div(class = "pp-answer-main pp-lead", paste("Total material handling cost =", format(result$total_cost, digits = 10, trim = TRUE, big.mark = ",", scientific = FALSE))),
        facility_from_chart(result)
      )
    })
    output$assignment_result <- shiny::renderUI({
      result <- assignment()
      rows <- result$assignment
      shiny::tagList(
        shiny::div(class = "pp-answer-main pp-lead", paste("Minimum total assignment cost =", format(result$total_cost, digits = 10, trim = TRUE, big.mark = ",", scientific = FALSE))),
        shiny::p("Optimal assignment from the Hungarian method."),
        if (any(rows$dummy)) shiny::p("A dummy machine occupies each unused location at zero cost."),
        shiny::tags$div(class = "table-responsive",
          shiny::tags$table(class = "table table-striped table-condensed",
            shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Machine"), shiny::tags$th("Assigned location"),
                                             shiny::tags$th("Cost"))),
            shiny::tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
              label <- if (rows$dummy[i]) paste(rows$machine[i], "(unused)") else rows$machine[i]
              shiny::tags$tr(shiny::tags$th(scope = "row", label),
                             shiny::tags$td(rows$location[i]),
                             shiny::tags$td(format(rows$cost[i], digits = 10, trim = TRUE, big.mark = ",", scientific = FALSE)))
            }))
          )
        )
      )
    })
    number <- function(value) format(value, digits = 10, trim = TRUE, big.mark = ",", scientific = FALSE)
    craft_state <- shiny::reactive(tryCatch(craft(), shiny.silent.error = identity))
    output$craft_ready <- shiny::renderText(if (inherits(craft_state(), "error")) "no" else "yes")
    shiny::outputOptions(output, "craft_ready", suspendWhenHidden = FALSE)
    output$craft_result <- shiny::renderUI({
      result <- craft_state()
      if (inherits(result, "error")) return(shiny::div(class = "alert alert-warning", role = "alert", conditionMessage(result)))
      applied <- result$candidates[result$candidates$selected, , drop = FALSE]
      shiny::tagList(
        shiny::div(class = "pp-answer-main", paste("Final flow-distance cost =", number(result$final_cost))),
        facility_step_cards(result, number),
        shiny::div(class = "pp-lead", sprintf("Savings %s. No remaining exchange reduces the cost.", number(result$initial_cost - result$final_cost)),
          pp_help("Each trip is multiplied by the rectilinear distance between the two department centres.",
            "An exchange swaps the two centres. The best exchange is applied until none reduces the cost.",
            "Every pair is tried here, as Assignment 4 asks. The full CRAFT only exchanges departments that touch or have equal areas, and it redraws the areas after each step.")))
    })
    output$craft_positions <- shiny::renderUI({
      end <- craft()$centroids
      start <- start_centroids()[rownames(end), , drop = FALSE]
      shiny::tags$div(class = "table-responsive",
        shiny::tags$table(class = "table table-striped table-condensed",
          shiny::tags$thead(shiny::tags$tr(lapply(c("Department", "Start X", "Start Y", "Final X", "Final Y"),
            function(label) shiny::tags$th(scope = "col", label)))),
          shiny::tags$tbody(lapply(seq_len(nrow(end)), function(i) {
            shiny::tags$tr(shiny::tags$th(scope = "row", rownames(end)[i]),
                           lapply(c(start[i, ], end[i, ]), function(value) shiny::tags$td(number(value))))
          }))))
    })
    layouts <- shiny::reactive({
      craft()
      start <- start_centroids()
      list("Start" = start, "After CRAFT" = craft()$centroids[rownames(start), , drop = FALSE])
    })
    flows <- shiny::reactive({ craft(); table <- trips(); table[, rownames(table), drop = FALSE] })
    pp_chart_server(input, output, session, "craft_plot", "Layout before and after", function(size) facility_flow_plot(layouts(), flows(), size),
      function(x, panel, y) {
        at <- layouts()[[panel]]
        spread <- function(values) max(diff(range(values)), 1e-9)
        i <- which.min(((at[, 1L] - x) / spread(at[, 1L]))^2 + ((at[, 2L] - y) / spread(at[, 2L]))^2)
        name <- rownames(at)[i]
        list(x = at[i, 1L], guide = FALSE, lines = c(Department = name, "X, Y" = paste(number(at[i, 1L]), number(at[i, 2L]), sep = ", "),
          "Trips out" = number(sum(flows()[name, ])), "Trips in" = number(sum(flows()[, name]))))
      })
    facility_swap_server(input, output, session, "craft_swap", start = function() { craft(); start_centroids() }, reset = reset,
      draw = function(positions, picked) facility_flow_plot(list("Your layout" = positions), flows(), 13, picked),
      describe = function(positions) sprintf("Your layout costs %s. CRAFT found %s.", number(fl_flow_cost(flows(), positions)), number(craft()$final_cost)))

    output$corelap_result <- shiny::renderUI({
      result <- corelap()
      shiny::div(class = "pp-answer-main pp-lead", paste("Placement order:", paste(result$order, collapse = ", ")),
        pp_help("TCR is the sum of a department's ratings with A = 6, E = 5, I = 4, O = 3, U = 2, X = 1.",
          "The highest TCR goes first. Then the department with the strongest rating to any placed one follows.",
          "Ties take the higher TCR, then the larger area, then the order of the table."))
    })
    output$corelap_tcr <- shiny::renderTable({
      result <- corelap()
      values <- apply(result$letters, 1L, function(row) paste(fl_closeness_values[row[nzchar(row)]], collapse = " + "))
      data.frame(Department = result$tcr$Department, Ratings = values, TCR = result$tcr$TCR)
    }, digits = 0)
    output$corelap_steps <- shiny::renderTable(corelap()$steps[c("Step", "Department", "Reason")], digits = 0)
    own <- facility_swap_server(input, output, session, "corelap_swap", start = function() corelap()$positions, reset = reset,
      draw = function(positions, picked) facility_block_plot(positions, corelap()$letters, corelap()$side, corelap()$area, picked),
      at = function(positions, x, y) facility_block_at(x, y, positions, corelap()$side),
      refuse = function(pair) {
        area <- corelap()$area
        if (!is.null(area) && !isTRUE(all.equal(area[[pair[1L]]], area[[pair[2L]]]))) sprintf(
          "%s and %s have different areas, so they cannot simply change places. Choose two departments with equal areas.", pair[1L], pair[2L])
      },
      describe = function(positions) shiny::span(if (is.null(corelap()$area)) "Areas are not given, so equal squares are used. " else "Block sizes follow the areas. ",
        sprintf("Adjacency score: %s.", number(fl_adjacency(corelap()$letters, positions, corelap()$side)$score)),
        pp_help("The score adds A = 64, E = 16, I = 4, O = 1, U = 0, X = -1024 over the departments that share a side.",
          "CORELAP places each department where its ratings with the neighbours are highest. Drawing every department as a square is a choice of our group.")))
    output$corelap_pairs <- shiny::renderTable(fl_adjacency(corelap()$letters, shiny::req(own()), corelap()$side)$pairs[c("Pair", "Rating", "Score")], digits = 0)
    output$craft_trace <- DT::renderDT({
      result <- tryCatch(craft(), shiny.silent.error = function(e) NULL)
      shiny::req(!is.null(result))
      candidates <- result$candidates
      candidates$selected <- ifelse(candidates$selected, "Applied", "")
      candidates[4:6] <- lapply(candidates[4:6], ap_format_number)
      names(candidates) <- c("Iteration", "Department 1", "Department 2", "Starting cost",
                             "Cost after exchange", "Saving", "Decision")
      DT::datatable(candidates, rownames = FALSE, selection = "none", class = "compact stripe",
                    options = list(ordering = FALSE, scrollX = TRUE, pageLength = 25, dom = if (nrow(candidates) > 25L) "tp" else "t",
                      columnDefs = list(list(className = "dt-right", targets = 3:5)))) |>
        DT::formatStyle("Decision", target = "row", backgroundColor = DT::styleEqual("Applied", "#dcebf5"), fontWeight = DT::styleEqual("Applied", "bold"))
    }, server = TRUE)
    list(from_to = from_to, assignment = assignment, craft = craft, corelap = corelap)
  })
}
