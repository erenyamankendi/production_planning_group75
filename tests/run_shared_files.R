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

  # Workbooks of the Excel test of January 2027. Each block starts with the finding it covers.
  excel_test <- function(name) file.path(app, "tests", "fixtures", "excel_findings", paste0(name, ".xlsx"))
  # B13: a file that its section can read is not called unusable. A text template still is.
  offset <- file.path(app, "tests", "fixtures", "excel_header_offset.xlsx")
  stopifnot(identical(guess(excel_test("rel")), "facility_layout"), identical(pp_library_problem(excel_test("rel"), "rel.xlsx"), ""),
            identical(guess(excel_test("itemsText")), "inventory"), identical(pp_library_problem(excel_test("itemsText"), "itemsText.xlsx"), ""),
            inherits(pp_library_read(offset, "offset.xlsx", "TextOnly"), "error"),
            inherits(tryCatch(pp_read_dataset(excel_test("rel"), "rel.xlsx", "Relationships"), error = identity), "error"))
  letters_found <- facility_read_file(excel_test("rel"), "rel.xlsx", facility_layout_tables)$relations
  stopifnot(identical(fl_corelap(fl_relations(facility_read_table(letters_found, "Chart"))$letters)$order, c("B", "C", "A")))
  item_file <- inv_read_items(excel_test("itemsText"), "itemsText.xlsx", "Data")
  top <- inv_abc(item_file$Item_code, as.numeric(item_file$Demand), as.numeric(item_file$Unit_cost))$table
  stopifnot(top$item[1] == "B", abs(top$share_percent[1] - 120 / 170 * 100) < 1e-9)
  cat("PASS B13 relationship charts and item lists with text numbers are accepted in the file list\n")

  # B20: Forecasting opens the worksheet with the series, and a choice stays with its own file.
  two <- excel_test("two")
  other <- file.path(folder, "other.xlsx") # the same worksheet names, with the data on the first one
  writexl::write_xlsx(list(Notes = data.frame(Period = 1:3, Demand = c(1, 2, 3)), Data = data.frame(Period = 1:4, Demand = 5:8)), other)
  testServer(server, {
    session$setInputs(`data-target` = "Demand", `data-period_column` = "Period", `data-time_unit` = "period", files = upload(c(two, other)))
    session$flushReact()
    stopifnot(identical(library$active()$forecasting, "f1"), length(dataset()$y) == 8L, pp_moving_average(dataset()$y, n = 3)$forecast == 70)
    session$setInputs(`data-sheet` = "Data")
    library$activate("forecasting", "f2"); session$flushReact()
    stopifnot(length(dataset()$y) == 3L) # its own first worksheet, not the Data worksheet chosen for the other file
    session$setInputs(`data-sheet` = "Notes"); session$setInputs(`data-sheet` = "Data")
    session$setInputs(`data-table_cell_edit` = list(row = 1L, col = 1L, value = "50"))
    stopifnot(identical(dataset()$y, c(50, 6, 7, 8)))
    library$activate("forecasting", "f1"); session$flushReact()
    stopifnot(length(dataset()$y) == 8L, dataset()$y[1] == 10)
    library$activate("forecasting", "f2"); session$flushReact()
    stopifnot(identical(dataset()$y, c(50, 6, 7, 8)))
  })
  cat("PASS B20 the worksheet with the series opens first and choices stay with their file\n")
})
