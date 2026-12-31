# Page frame: the start page, the side menu and the list of features added by the group.
pp_sections <- list(
  list(id = "forecasting", title = "Forecasting", group = "Demand", text = "Predict the next periods with averages, smoothing, seasonal methods or ARIMA."),
  list(id = "learning", title = "Learning Curve", group = "Production", text = "See how unit time falls as you produce more."),
  list(id = "aggregate", title = "Aggregate Planning", group = "Production", text = "Decide workers, production and inventory for each period."),
  list(id = "inventory", title = "Inventory Planning", group = "Production", text = "Find how much to order and when to order."),
  list(id = "facility_layout", title = "Facility Layout", group = "Facility", text = "Place departments and machines to reduce travel inside the plant."),
  list(id = "facility_location", title = "Facility Location", group = "Facility", text = "Choose where to open a new facility."))

# Only features that work in the app and that no assignment asks for.
pp_extras <- list(
  list(section = "data", title = "Shared files",
    text = "Upload several files once and use them in every section.",
    check = "Upload two files, then open the sections. Each one lists both files under Data source."),
  list(section = "data", title = "Reset",
    text = "Puts a section back to its first state. Your files stay.",
    check = "Change a value, choose Reset and look at the value again."),
  list(section = "forecasting", title = "Compare methods",
    text = "Hides the last periods and shows which method forecasts them best.",
    check = "Delete the last periods under Check or edit data, run the best method with the settings in the table and compare its forecasts with the deleted values."),
  list(section = "forecasting", title = "Example data and suggested season length",
    text = "Loads a small series, and suggests the season length of a series without dates.",
    check = "Load the example. The demand peaks every fourth period, so the season length must be 4."),
  list(section = "forecasting", title = "95% prediction interval",
    text = "Shows how far the real value may fall from the forecast.",
    check = "Outside Box-Jenkins, calculate forecast \u00b1 1.96 \u00d7 1.25 \u00d7 MAD by hand."),
  list(section = "forecasting", title = "Chart values and enlarge",
    text = "Point at a chart to read its values, or open it in a large window.",
    check = "Compare the values under the pointer with the forecast table."),
  list(section = "forecasting", title = "Errors over time",
    text = "Shows whether the Box-Jenkins errors still have a pattern.",
    check = "Plot the Error column of the forecast table in Excel."),
  list(section = "forecasting", title = "Additive seasonality",
    text = "For series whose seasonal difference stays the same size. The course uses multiplicative.",
    check = "Subtract the moving average from the demand, then average the differences of each season."),
  list(section = "forecasting", title = "Send to Aggregate Planning",
    text = "Uses the forecast as planning demand.",
    check = "Send a forecast. The demand in Aggregate Planning must equal the forecast on this page."),
  list(section = "aggregate", title = "Compare plans",
    text = "Shows the cost of every planning method in one table.",
    check = "Run each method in step 3 with the settings in the table. The total costs must match, but with a payroll the table also adds the idle workers to transportation."),
  list(section = "aggregate", title = "Example problem",
    text = "Fills steps 1 and 2 with the Densepack problem of the textbook.",
    check = "Run the level plan with the example. It must need 411 workers."),
  list(section = "aggregate", title = "Critical months and best periods",
    text = "Helps to choose when the workforce changes in a mixed plan.",
    check = "Divide cumulative net demand by cumulative working days \u00d7 K. The largest ratio gives the critical month."),
  list(section = "aggregate", title = "Several forecast periods",
    text = "All periods sent from Forecasting become planning periods.",
    check = "Compare the period table of step 1 with the forecast table."),
  list(section = "aggregate", title = "Automatic idle cost",
    text = "Fills the idle cost when the wage is entered per worker per day.",
    check = "Divide the daily wage by K."),
  list(section = "aggregate", title = "Manual planning table",
    text = "Enter periods, demand and working days without a file.",
    check = "Type the values of a planning file. The plan must match the plan from that file."),
  list(section = "forecasting", title = "Send to Inventory Planning",
    text = "Uses the average forecast as the demand of EOQ, EPQ and discount.",
    check = "Average the sent periods of the forecast table. The Demand box must show the same number."),
  list(section = "inventory", title = "Demand from a forecast",
    text = "Fills the demand and warns when the forecast is not constant.",
    check = "Compare the lowest and highest forecast in the warning with the forecast table."),
  list(section = "inventory", title = "Chart values and enlarge",
    text = "Point at a chart to read its values, or open it in a large window.",
    check = "Point at the peak of the EOQ chart. It must equal Q."),
  list(section = "learning", title = "Chart values and enlarge",
    text = "Point at the curve to read the time of a unit.",
    check = "Compare unit 2, 4 or 8 with the table of doublings."),
  list(section = "facility_layout", title = "CORELAP",
    text = "Places the departments from a relationship chart. With areas, the blocks have their real sizes.",
    check = "Add the ratings of each department with A = 6, E = 5, I = 4, O = 3, U = 2, X = 1. The highest total goes first."),
  list(section = "facility_layout", title = "Layout drawings and your own exchange",
    text = "Shows the layout before and after. Click two departments to exchange them.",
    check = "Exchange the pair marked Applied in iteration 1. The cost must match the table."),
  list(section = "facility_layout", title = "Distances from coordinates",
    text = "Fills the distances of the From-to chart from the department centres.",
    check = "Calculate |x1 - x2| + |y1 - y2| for one pair."),
  list(section = "facility_layout", title = "One file for all tables, delete and undo",
    text = "An Excel file fills the tables. Rows and columns can be deleted and brought back.",
    check = "Download the tables, change one value in Excel and add the file again."),
  list(section = "facility_location", title = "Map",
    text = "Shows the points, the candidates and the best points together.",
    check = "Compare the coordinates under the pointer with the tables."),
  list(section = "facility_location", title = "Best possible point",
    text = "Tells how far the best candidate is from the best point of the map.",
    check = "Find the weighted median in Single new facility. Its load-distance is the best possible score."),
  list(section = "facility_location", title = "One file for all tables, delete and undo",
    text = "An Excel file fills the tables. Rows and columns can be deleted and brought back.",
    check = "Download the tables, change one value in Excel and add the file again."))

# Calls clear() each time the user resets a section. reset is a reactive counter of that section.
pp_on_reset <- function(reset, clear) if (is.function(reset)) shiny::observeEvent(reset(), clear(), ignoreInit = TRUE, priority = 50)

pp_extra_mark <- function() {
  shiny::tags$span(class = "pp-extra-mark", title = "Added by Group 75", "aria-label" = "Added by Group 75", "\u2726")
}

pp_extra_list <- function(section = "home") {
  titles <- c(data = "Data Management", stats::setNames(vapply(pp_sections, function(s) s$title, character(1)),
                                                        vapply(pp_sections, function(s) s$id, character(1))))
  shown <- if (identical(section, "home")) pp_extras else Filter(function(extra) extra$section == section, pp_extras)
  if (!length(shown)) return(shiny::p("Nothing extra here. This section contains what the assignment asks for."))
  groups <- unique(vapply(shown, function(extra) extra$section, character(1)))
  shiny::div(class = "pp-extra-list", lapply(groups, function(group) shiny::tagList(
    if (identical(section, "home")) shiny::h5(titles[[group]]),
    lapply(Filter(function(extra) extra$section == group, shown), function(extra) shiny::tags$details(
      shiny::tags$summary(shiny::strong(extra$title), " ", extra$text),
      shiny::p(shiny::strong("How to check: "), extra$check))))))
}

pp_nav_link <- function(id, title) shiny::tags$button(type = "button", class = "pp-nav-link", "data-pp-go" = id, title)

pp_side_menu <- function() {
  groups <- unique(vapply(pp_sections, function(s) s$group, character(1)))
  shiny::tags$aside(class = "pp-side",
    shiny::div(class = "pp-brand", "Production Planning & Control"),
    shiny::tags$nav("aria-label" = "Sections",
      shiny::div(class = "pp-nav-group", pp_nav_link("home", "Home"), pp_nav_link("data", "Data Management")),
      lapply(groups, function(group) shiny::div(class = "pp-nav-group", shiny::div(class = "pp-nav-title", group),
        lapply(Filter(function(s) s$group == group, pp_sections), function(s) pp_nav_link(s$id, s$title))))))
}

pp_home_ui <- function() {
  card <- function(s) shiny::tags$button(type = "button", class = "pp-card", "data-pp-go" = s$id,
    shiny::tags$span(class = "pp-card-title", s$title), shiny::tags$span(class = "pp-card-text", s$text))
  cards <- function(groups) shiny::div(class = "pp-cards", lapply(Filter(function(s) s$group %in% groups, pp_sections), card))
  shiny::div(class = "pp-home",
    shiny::h2("What do you want to plan?"),
    shiny::div(class = "pp-panel pp-start",
      shiny::div(shiny::h3("Start here: Data Management"),
        shiny::p("Upload every file you will work with today. Each section can use them, and you can still add a file or enter values inside a section."),
        shiny::fileInput("home_files", "Excel (.xlsx) or CSV files", multiple = TRUE, accept = c(".xlsx", ".csv"),
                         placeholder = "No file selected"),
        shiny::tags$button(type = "button", class = "btn btn-default", "data-pp-go" = "data", "Open Data Management")),
      shiny::uiOutput("home_file_list")),
    shiny::h4("Demand and production"), cards(c("Demand", "Production")),
    shiny::h4("Facility"), cards("Facility"))
}

pp_home_files <- function(library) {
  files <- library$files()
  if (!length(files)) return(shiny::p(class = "pp-empty", "Your files will be listed here with the section that uses them."))
  shiny::tags$table(class = "table pp-files",
    shiny::tags$thead(shiny::tags$tr(shiny::tags$th(scope = "col", "Your files"), shiny::tags$th(scope = "col", "Used in"))),
    shiny::tags$tbody(lapply(unname(files), function(file) {
      used <- library$used_in(file$id)
      shiny::tags$tr(shiny::tags$th(scope = "row", file$name),
        shiny::tags$td(if (length(used)) paste(used, collapse = ", ")
          else if (file$use != "none") paste0(pp_library_uses[[file$use]], " (not selected, another file is in use)") else "Not used yet"))
    })))
}
