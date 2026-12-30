# Shared files: one upload serves every section, sections stay independent and edits survive a file change.
local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  app <- if (is.na(script)) getwd() else dirname(dirname(normalizePath(script)))
  suppressPackageStartupMessages(library(shiny))
  for (file in list.files(file.path(app, "R"), full.names = TRUE)) sys.source(file, envir = globalenv())
  folder <- tempfile("shared-"); dir.create(folder)
  csv <- function(name, data) { path <- file.path(folder, name); write.csv(data, path, row.names = FALSE); path }
  demand <- csv("demand.csv", data.frame(Period = 1:8, Demand = c(200, 250, 175, 186, 225, 285, 305, 190)))
  sales <- csv("sales.csv", data.frame(Period = 1:6, Sales = 51:56))
  plan <- csv("plan.csv", data.frame(Month = c("Jan", "Feb"), Demand = c(1280, 640), Working_days = c(20, 24)))
  items <- csv("items.csv", data.frame(Item = c("X", "Y"), Demand = c(8, 3), Unit_cost = c(10, 5)))
  news <- csv("news.csv", data.frame(Demand = c(50, 100), Probability = c(0.4, 0.6)))
  points <- csv("points.csv", data.frame(Name = c("A", "B"), X = c(0, 8), Y = c(0, 2), Load = c(20, 30)))
  upload <- function(paths) data.frame(name = basename(paths), size = 1, type = "", datapath = paths)
  guess <- function(path) pp_library_inspect(path, basename(path))
  stopifnot(identical(vapply(c(demand, plan, items, news, points), guess, character(1), USE.NAMES = FALSE),
                      c("forecasting", "aggregate", "inventory", "newsvendor", "facility_location")))
  cat("PASS a section is suggested from the column names\n")

  server <- function(input, output, session) {
    library <- pp_library_create()
    dataset <- data_management_server("data", library = library)
    aggregate_planning_server("aggregate", library = library)
    observeEvent(input$files, library$add(input$files))
  }
  testServer(server, {
    session$setInputs(files = upload(c(demand, sales, plan, items)))
    session$setInputs(`data-target` = "Demand", `data-period_column` = "Period", `data-time_unit` = "period",
                      `data-separator` = "auto", `data-decimal` = "auto")
    session$flushReact()
    stopifnot(identical(library$active(), list(forecasting = "f1", aggregate = "f3", inventory = "f4")), length(dataset()$y) == 8)
    cat("PASS every section receives its own file\n")
    session$setInputs(`data-table_cell_edit` = list(row = 1L, col = 1L, value = "210"))
    library$activate("forecasting", "f2"); session$flushReact()
    session$setInputs(`data-target` = "Sales")
    stopifnot(identical(dataset()$y, as.numeric(51:56)))
    library$activate("forecasting", "f1"); session$flushReact()
    session$setInputs(`data-target` = "Demand")
    stopifnot(dataset()$y[1] == 210, identical(library$active()$aggregate, "f3"))
    cat("PASS edits stay with their file when the file changes\n")
    library$remove("f1"); session$flushReact()
    stopifnot(identical(library$active()$forecasting, "f2"))
    library$add(upload(file.path(folder, "demand.csv"))); library$add(upload(file.path(folder, "demand.csv")))
    names <- vapply(library$files(), function(file) file$name, character(1))
    stopifnot(!anyDuplicated(names), "demand (2).csv" %in% names)
    cat("PASS removing a file moves to the next one and equal names stay distinct\n")
  })

  prepare <- function(session, source, ...) {
    session$setInputs(source = source, separator = "auto", decimal = "auto", demand_unit = "units", planning_unit = "units",
      days_unit = "days", currency = "USD", starting_workforce = 10, starting_inventory = 0, ending_inventory = 0,
      ending_mode = "minimum", productivity_mode = "manual", productivity = 2, regular_basis = "unit",
      hiring = 1, firing = 1, holding = 1, regular = 1, overtime = 1, subcontract = 1, ...)
  }
  from_file <- from_table <- NULL
  testServer(aggregate_planning_server, {
    prepare(session, "file", file = upload(plan), period_column = "Month", demand_column = "Demand", days_column = "Working_days")
    from_file <<- periods()
  })
  testServer(aggregate_planning_server, {
    prepare(session, "manual", manual_periods = "Period,Demand,Working_days\nJan,1280,20\nFeb,640,24")
    from_table <<- periods()
  })
  stopifnot(isTRUE(all.equal(from_file, from_table, check.attributes = FALSE)))
  cat("PASS manual periods give the same plan input as the file\n")

  testServer(aggregate_planning_server, {
    prepare(session, "file", file = upload(plan), period_column = "Month", demand_column = "Demand", days_column = "Working_days")
    session$setInputs(edit_table_cell_edit = list(row = 1L, col = 1L, value = "1300"))
    stopifnot(identical(periods()$demand, c(1300, 640)))
    session$setInputs(edit_table_cell_edit = list(row = 1L, col = 1L, value = "many"))
    stopifnot(identical(periods()$demand, c(1300, 640)))
    session$setInputs(edit_table_rows_selected = 2L, edit_delete = 1L)
    stopifnot(nrow(periods()) == 1L)
    session$setInputs(edit_undo = 1L)
    stopifnot(identical(periods()$demand, c(1280, 640)))
  })
  cat("PASS file data can be edited and restored inside a section\n")

  fit <- pp_moving_average(c(10, 20, 30, 50), n = 3)
  stopifnot(identical(fit$errors[4], -30), identical(fit$metrics$mad, 30)) # F4 - D4 = 20 - 50
  cat("PASS errors are forecast minus actual, as in the course\n")
})
