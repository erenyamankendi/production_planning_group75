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
  shiny::tabsetPanel(id = ns("method"),
    shiny::tabPanel("From-to chart", value = "from_to",
      shiny::h3("From-to chart"),
      shiny::p("Rows are origins and columns are destinations. Enter trips for the same planning period and distances in the same unit."),
      shiny::fluidRow(
        shiny::column(6, facility_table_input(ns("trips"), "Trips between departments", trips, grow_columns = TRUE)),
        shiny::column(6, facility_table_input(ns("distances"), "Distance between departments", distances, grow_columns = TRUE))
      ),
      shiny::numericInput(ns("unit_cost"), "Cost per trip per unit of distance", value = 1, min = 0),
      shiny::uiOutput(ns("from_result"))
    ),
    shiny::tabPanel("Assignment model", value = "assignment",
      shiny::h3("Machine-to-location assignment"),
      facility_table_input(ns("costs"), "Cost by machine and location", costs,
        help = "Use one row per machine and one column per location. Enter M for a forbidden assignment.",
        grow_columns = TRUE),
      shiny::uiOutput(ns("assignment_result"))
    ),
    shiny::tabPanel("Pairwise exchange (CRAFT)", value = "craft",
      shiny::h3("Pairwise exchange (CRAFT)"),
      shiny::p("Enter departmental centroids in the same coordinate system. Each directed flow is multiplied by the rectilinear distance between its endpoints."),
      shiny::fluidRow(
        shiny::column(5, facility_table_input(ns("centroids"), "Starting centroids", centroids)),
        shiny::column(7, facility_table_input(ns("flow"), "Directed flow by department", trips, grow_columns = TRUE))
      ),
      shiny::uiOutput(ns("craft_result")),
      DT::DTOutput(ns("craft_trace"))
    )
  )
}

# Keep each row and column total beside the corresponding route costs. Use
# semantic headers so users can identify the origin and destination of a cell.
facility_from_chart <- function(result) {
  cost <- result$cost
  tags <- shiny::tags
  number <- function(value) format(value, digits = 10, trim = TRUE)
  rows <- lapply(seq_len(nrow(cost)), function(i) {
    cells <- lapply(seq_len(ncol(cost)), function(j) {
      value <- number(cost[i, j])
      if (result$largest[i, j]) {
        tags$td(class = "warning", tags$strong(value), tags$span(class = "sr-only", " (largest cost)"))
      } else {
        tags$td(value)
      }
    })
    tags$tr(tags$th(scope = "row", rownames(cost)[i]), cells, tags$td(tags$strong(number(result$row_totals[i]))))
  })
  tags$div(class = "table-responsive",
    tags$table(class = "table table-bordered table-condensed",
      tags$caption("Route cost equals trips times distance times unit cost. The largest route costs are highlighted in bold."),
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

facility_layout_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    validated <- function(expr) {
      tryCatch(expr, error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e))))
    }
    read_matrix <- function(value, label, allow_m = FALSE) {
      facility_matrix(facility_read_table(value, label), label, allow_m = allow_m)
    }
    from_to <- shiny::reactive(validated({
      trips <- read_matrix(input$trips, "Trips")
      distances <- read_matrix(input$distances, "Distances")
      fl_from_to(trips, distances, input$unit_cost)
    }))
    assignment <- shiny::reactive(validated({
      fl_assignment(read_matrix(input$costs, "Machine costs", allow_m = TRUE))
    }))
    start_centroids <- shiny::reactive({
      table <- facility_columns(facility_read_table(input$centroids, "Centroids"),
                                c("Department", "X", "Y"), "Centroids")
      coords <- cbind(X = facility_numeric(table$X, "Centroid X"),
                      Y = facility_numeric(table$Y, "Centroid Y"))
      rownames(coords) <- trimws(table$Department)
      coords
    })
    craft <- shiny::reactive(validated({
      fl_craft(read_matrix(input$flow, "Directed flow"), start_centroids())
    }))

    # Render an invalid input once per method. Its dependent tables disappear
    # immediately and return when the current inputs are valid again.
    output$from_result <- shiny::renderUI({
      result <- from_to()
      shiny::tagList(
        shiny::h4(paste("Total material handling cost =", format(result$total_cost, digits = 10, trim = TRUE))),
        facility_from_chart(result)
      )
    })
    output$assignment_result <- shiny::renderUI({
      result <- assignment()
      rows <- result$assignment
      shiny::tagList(
        shiny::h4(paste("Minimum total assignment cost =", format(result$total_cost, digits = 10, trim = TRUE))),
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
                             shiny::tags$td(format(rows$cost[i], digits = 10, trim = TRUE)))
            }))
          )
        )
      )
    })
    output$craft_result <- shiny::renderUI({
      result <- craft()
      end <- result$centroids
      start <- start_centroids()[rownames(end), , drop = FALSE]
      swaps <- sum(result$candidates$selected)
      number <- function(value) format(value, digits = 10, trim = TRUE)
      shiny::tagList(
        shiny::h4(paste("Final flow-distance cost =", number(result$final_cost))),
        shiny::p(sprintf("Starting cost %s. Savings %s. Exchanges applied %d. No remaining pair reduces the cost.",
                         number(result$initial_cost), number(result$initial_cost - result$final_cost), swaps)),
        shiny::h4("Centroid positions"),
        shiny::tags$div(class = "table-responsive",
          shiny::tags$table(class = "table table-striped table-condensed",
            shiny::tags$thead(shiny::tags$tr(lapply(c("Department", "Start X", "Start Y", "Final X", "Final Y"),
              function(label) shiny::tags$th(scope = "col", label)))),
            shiny::tags$tbody(lapply(seq_len(nrow(end)), function(i) {
              shiny::tags$tr(shiny::tags$th(scope = "row", rownames(end)[i]),
                             lapply(c(start[i, ], end[i, ]), function(value) shiny::tags$td(number(value))))
            }))
          )
        ),
        shiny::h4("Candidate exchanges by iteration"),
        shiny::p("Each saving is measured against the starting cost of that iteration. The Applied row gives the layout for the next iteration.")
      )
    })
    output$craft_trace <- DT::renderDT({
      result <- tryCatch(craft(), shiny.silent.error = function(e) NULL)
      shiny::req(!is.null(result))
      candidates <- result$candidates
      candidates$selected <- ifelse(candidates$selected, "Applied", "")
      names(candidates) <- c("Iteration", "Department 1", "Department 2", "Starting cost",
                             "Cost after exchange", "Saving", "Decision")
      DT::datatable(candidates, rownames = FALSE, selection = "none", class = "compact stripe",
                    options = list(order = list(), scrollX = TRUE, pageLength = 25))
    }, server = TRUE)
    list(from_to = from_to, assignment = assignment, craft = craft)
  })
}
