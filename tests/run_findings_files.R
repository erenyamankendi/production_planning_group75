# File reading, cell types and periods: B26, B34, B35, B36, B37, B46, B47.
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L]))), "findings_helper.R"))
paths <- findings_app()
book <- function(name) file.path(paths$fixtures, paste0(name, ".xlsx"))
read <- function(name, sheet = "Data", ...) pp_read_dataset(book(name), paste0(name, ".xlsx"), sheet = sheet, ...)
read_csv <- function(..., decimal = "auto") pp_read_dataset(csv_file(...), "data.csv", decimal = decimal)
average_3 <- function(y) pp_moving_average(y, n = 3)$forecast

# Runs the data box of Forecasting with a file and gives `code` its inside.
forecasting <- function(path, code, sheet = NULL, period = "", target = "", unit = "period") {
  code <- substitute(code); caller <- parent.frame()
  seen <- new.env()
  shiny::testServer(data_management_server, session = recording_session(seen), {
    session$setInputs(period_column = "", target = "", time_unit = unit, separator = "auto", decimal = "auto", sheet = sheet)
    session$setInputs(file = upload_file(path))
    if (!is.null(sheet)) session$setInputs(sheet = sheet)
    session$setInputs(period_column = period, target = target, time_unit = unit)
    edit <- function(row, column, value) {
      session$setInputs(table_cell_edit = list(row = row, col = match(column, names(rv$data)) - 1L, value = value))
      # The browser sends the series the server has selected.
      if (!is.null(seen$target)) session$setInputs(target = seen$target)
    }
    state <- function() tryCatch(bundle(), error = conditionMessage)
    run_inside(code, caller, environment())
  })
}

# ---------------------------------------------------------------- B26
check("B26 a first record with a number like a year is kept, as number and as text, in Excel and CSV", {
  for (year in c(1899, 1900, 1999, 2000, 2100, 2101)) {
    rows <- c(sprintf("Jan,%d", year), "Feb,2101", "Mar,2200")
    for (data in list(read("first_row", paste0("n", year)), read("first_row", paste0("t", year)), read_csv(rows),
                      read_csv(gsub(",", ";", rows, fixed = TRUE)), read_csv(gsub("([^,]+)", '"\\1"', rows)))) {
      same(data[[1L]], c("Jan", "Feb", "Mar")); same(data[[2L]], c(year, 2101, 2200))
    }
  }
  same(sum(read("first_row", "n2000")[[2L]]), 6301)
})
check("B26 the forecast uses all three records", {
  for (path in c(book("first_row"), csv_file("Jan,2000", "Feb,2101", "Mar,2200"))) {
    forecasting(path, { same(state()$y, c(2000, 2101, 2200)); same(state()$labels[1:3], c("Jan", "Feb", "Mar")) },
      sheet = "n2000", period = "Column A", target = "Column B")
  }
})
check("B26 real column names stay column names", {
  header <- function(sheet) attr(read("first_row", sheet, text_numbers = FALSE), "pp_header_row")
  for (sheet in c("Line", "Hat", "Department", "Corner", "Period")) same(header(sheet), 1L)
  same(names(read("first_row", "Line")), c("Line", "2024", "2025"))
  same(names(read_csv("Line,2024,2025", "A,5,6", "B,7,8")), c("Line", "2024", "2025"))
  same(names(read_csv("Department,1,2", "1,0,3", "2,4,0")), c("Department", "1", "2"))
  same(names(read_csv("Period,Demand", "1,2000", "2,2001")), c("Period", "Demand"))
  same(names(read_csv("Period,2024", "1,20", "2,21")), c("Period", "2024"))
})
check("B26 codes and single letters in the first record are data", {
  same(read("first_row", "Codes")[[2L]], c(2000, 2101, 2200))
  same(read("first_row", "Letters")[[2L]], c(2024, 2030, 2040))
  same(read_csv("x,2000", "y,2101", "z,2200")[[2L]], c(2000, 2101, 2200))
})
check("B26 an unclear first row loses nothing and the user can switch it both ways", {
  same(read("first_row", "Unclear")[[2L]], c(2000, 2101, 2200))
  for (path in c(book("first_row"), csv_file("Plant,2000", "Depot,2101", "Store,2200"))) forecasting(path, {
    same(nrow(rv$data), 3L); has(output$left_out$html, "Use row 1 as column names")
    session$setInputs(left_out_first_row = 1)
    same(nrow(rv$data), 2L); same(names(rv$data), c("Plant", "2000")); has(output$left_out$html, "Plant | 2000"); has(output$left_out$html, "Read it as data")
    session$setInputs(left_out_first_row = 2)
    same(nrow(rv$data), 3L)
  }, sheet = "Unclear")
  forecasting(book("first_row"), {
    same(nrow(rv$data), 2L); has(output$left_out$html, "Hat | 2024 | 2025")
    session$setInputs(left_out_first_row = 1)
    same(nrow(rv$data), 3L); same(rv$data[[2L]], c(2024, 5, 7))
  }, sheet = "Hat")
  forecasting(book("first_row"), lacks(html_of(output$left_out), "Read it as data"), sheet = "Period")
})
check("B26 aggregate planning and inventory offer the same choice", {
  shiny::testServer(aggregate_planning_server, {
    session$setInputs(source = "file", separator = "auto", decimal = "auto", file = upload_file(csv_file("Jan,2000,20", "Feb,2101,21", "Mar,2200,22")))
    same(nrow(imported()), 3L); has(output$left_out$html, "Use row 1 as column names")
    session$setInputs(left_out_first_row = 1); same(nrow(imported()), 2L)
  })
  shiny::testServer(inventory_server, {
    session$setInputs(method = "abc", file = upload_file(csv_file("Bolt,2000,1", "Nut,2101,2", "Pin,2200,3")))
    same(nrow(file_items()), 3L); has(output$left_out$html, "Use row 1 as column names")
    session$setInputs(left_out_first_row = 1); same(nrow(file_items()), 2L)
  })
})

# ---------------------------------------------------------------- B34
check("B34 the name above the values is the header of a one-column report", {
  data <- read("one_column", "Report")
  same(names(data), "Demand"); same(data$Demand, c(16, 17, 20)); same(sum(data$Demand), 53); same(attr(data, "pp_header_row"), 2L)
  forecasting(book("one_column"), {
    same(state()$y, c(16, 17, 20)); has(output$left_out$html, "Talep raporu")
    edit(2L, "Demand", "")
    has(state(), "rows: 2")
  }, sheet = "Report", target = "Demand")
})
check("B34 no number of a one-column list becomes a header", {
  same(read("one_column", "Plain")[[1L]], c(10, 20, 30))
  same(attr(read("one_column", "Plain"), "pp_no_header"), TRUE)
})
check("B34 gaps, text numbers, other names and normal tables", {
  data <- read("one_column", "Gap"); same(names(data), "Demand"); same(data$Demand, c(16, 17, 20))
  data <- read("one_column", "Unknown"); same(names(data), "Kutular"); same(data$Kutular, c(16, 17, 20))
  data <- read("one_column", "Table"); same(names(data), c("Period", "Demand")); same(data$Demand, c(16, 17, 20))
})
check("B34 a wrong cell is named with its real address", {
  for (case in list(c("Wrong", 2, "A4"), c("WrongFirst", 1, "A3"))) forecasting(book("one_column"), {
    has(state(), sprintf('Column Demand is not numeric: row %s holds "hata"', case[2L])); has(state(), paste("cell", case[3L]))
    edit(as.integer(case[2L]), "Demand", "18"); same(state()$y[as.integer(case[2L])], 18)
  }, sheet = case[1L], target = "")
})

# ---------------------------------------------------------------- B35
check("B35 numbers and decimal comma texts of one Excel column are read together", {
  data <- read("mixed_numbers"); same(data$Demand, c(10.5, 12.5, 13.5)); same(sum(data$Demand), 36.5)
  forecasting(book("mixed_numbers"), { same(state()$y, c(10.5, 12.5, 13.5)); same(state()$future[1L], "2026-04") },
    sheet = "Data", period = "Date", target = "Demand", unit = "month")
  same(read("mixed_numbers", "Negative")$Demand, c(10.5, 12.5, -13.5))
  same(read("mixed_numbers", "Blank")$Demand, c(10.5, 12.5, NA, -13.5))
})
check("B35 a numeric total taken back as data keeps its type", {
  same(read("mixed_numbers", "Total")$Demand, c(10.5, 12.5, 13.5))
  data <- read("mixed_numbers", "Total", keep_summary = TRUE)
  same(data$Demand, c(10.5, 12.5, 13.5, 36.5)); same(data$Code, c("007", "008", "009", NA))
})
check("B35 codes and unclear or conflicting texts are not guessed", {
  data <- read("mixed_numbers", "Codes"); same(data$Code, c("007", "8", "009")); same(data$Demand, c(10, 12.5, 13.5))
  for (sheet in c("Point", "Comma", "Conflict")) {
    result <- tryCatch(read("mixed_numbers", sheet)$Demand, error = conditionMessage)
    if (!is.character(result)) stop(sheet, " was read as ", paste(result, collapse = ", "))
  }
})
check("B35 an unclear value is named with its cell and can be settled by the user", {
  for (case in list(c("Point", "1.500", "B2", "1500"), c("Comma", "1,500", "B2", "1.5"))) forecasting(book("mixed_numbers"), {
    has(state(), case[2L]); has(state(), paste("cell", case[3L]))
    edit(1L, "Demand", case[4L]); same(state()$y, c(as.numeric(case[4L]), 12.5, 13))
  }, sheet = case[1L], period = "Date", unit = "month")
  # Another edit in the column does not settle the unclear cell.
  forecasting(book("mixed_numbers"), { edit(3L, "Demand", "14.25"); same(is.character(rv$data$Demand), TRUE) }, sheet = "Point", period = "Date", unit = "month")
})
check("B35 only the wrong cell of a comma column is named and its correction frees the column", {
  for (typed in c("11.5", "11,5")) forecasting(book("mixed_numbers"), {
    has(state(), 'row 3 holds "hata"'); has(state(), "cell B4")
    edit(3L, "Demand", typed); same(state()$y, c(10.5, 12.5, 11.5, 13.5))
  }, sheet = "Wrong", period = "Date", unit = "month")
  shiny::testServer(aggregate_planning_server, {
    session$setInputs(source = "file", separator = "auto", decimal = "auto", file = upload_file(book("mixed_numbers")))
    session$setInputs(worksheet = "Plan")
    session$setInputs(demand_unit = "units", planning_unit = "units", days_unit = "days", period_column = "Month", demand_column = "Demand", days_column = "Working_days")
    has(message_of(periods()), "rows: 3")
    session$setInputs(edit_table_cell_edit = list(row = 3L, col = 1L, value = "700.5"))
    same(periods()$demand, c(1280.5, 640.5, 700.5))
  })
})

# ---------------------------------------------------------------- B36
check("B36 one wrong cell does not remove the hours of the others", {
  for (case in list(list("Last", 4L, "2024-02-29 00:00"), list("First", 1L, "2024-02-28 21:00"), list("Middle", 2L, "2024-02-28 22:00"))) {
    forecasting(book("hours"), {
      has(state(), sprintf("row %d (bad)", case[[2L]])); has(state(), paste0("cell A", case[[2L]] + 1L))
      edit(case[[2L]], "Date", case[[3L]])
      same(state()$labels, c("2024-02-28 21:00", "2024-02-28 22:00", "2024-02-28 23:00", "2024-02-29 00:00", "2024-02-29 01:00"))
      same(state()$y, 10:13)
    }, sheet = case[[1L]], period = "Date", target = "Demand", unit = "hour")
  }
})
check("B36 an empty time is named, and date columns stay dates", {
  forecasting(book("hours"), { has(state(), "missing in row 3"); has(state(), "cell A4") }, sheet = "Blank", period = "Date", target = "Demand", unit = "hour")
  same(read("hours", "Days")$Date, c("2024-02-27", "2024-02-28", "bad", "2024-03-01"))
  forecasting(book("hours"), { edit(3L, "Date", "2024-02-29"); same(state()$labels[5L], "2024-03-02") }, sheet = "Days", period = "Date", target = "Demand", unit = "day")
  # A date without a time among times is named, not read as midnight.
  forecasting(book("hours"), has(state(), "row 3 (2024-02-28)"), sheet = "Mixed", period = "Date", target = "Demand", unit = "hour")
  same(read("hours", "Seconds")$Date[1L], "2024-02-28 21:00:30")
})
check("B36 a time can be edited and set back", {
  forecasting(book("hours"), {
    same(state()$labels[5L], "2024-02-29 01:00")
    edit(2L, "Date", "2024-02-28 22:30"); has(state(), "irregular")
    edit(2L, "Date", "2024-02-28T22:00:00Z"); same(state()$labels[2L], "2024-02-28 22:00")
  }, sheet = "Clean", period = "Date", target = "Demand", unit = "hour")
  same(pp_guess_time_unit(c("2024-02-28 21:00", "2024-02-28 22:00", "2024-02-28 23:00")), "hour")
})

# ---------------------------------------------------------------- B37
coded <- c("Period,Code,Demand", "001,007,10", "002,008,20", "003,009,30")
check("B37 codes of a CSV keep their zeros with every separator, quoting and encoding", {
  files <- list(coded, gsub(",", ";", coded, fixed = TRUE), gsub(",", "\t", coded, fixed = TRUE), gsub("([^,]+)", '"\\1"', coded))
  for (rows in files) {
    data <- read_csv(rows)
    same(data$Period, c("001", "002", "003")); same(data$Code, c("007", "008", "009")); same(data$Demand, c(10, 20, 30))
  }
  turkish <- csv_file(iconv(c("D\u00f6nem;\u00dcr\u00fcn kodu;Talep", "\u015eubat;007;10,5", "Mart;1;12,5"), "UTF-8", "CP1254"))
  data <- pp_read_dataset(turkish, "data.csv")
  same(data[[2L]], c("007", "1")); same(data$Talep, c(10.5, 12.5)); same(data[[1L]], c("\u015eubat", "Mart"))
})
check("B37 codes written in other number forms stay as they are, and measures stay numbers", {
  data <- read_csv("Item code,Rate,Demand", "1.10,0.5,010", "1E5,0.25,020", "T,1,030")
  same(data[[1L]], c("1.10", "1E5", "T")); same(data$Rate, c(0.5, 0.25, 1)); same(data$Demand, c(10, 20, 30))
  same(read_csv("Period,Serial,Demand", "1,12345678901234567,5", "2,12345678901234568,6")$Serial, c("12345678901234567", "12345678901234568"))
  same(read_csv("Period,Demand", "1,10", "2,20")$Period, 1:2)
  # An Excel cell holds the number 7 even when it is shown as 007, so no zeros are made up.
  same(read("mixed_numbers", "Codes")$Code[2L], "8")
})
check("B37 numeric periods are still checked for order and gaps", {
  has(message_of({ d <- read_csv("Period,Demand", "1,10", "2,20", "4,30"); pp_index(d$Period, 3) }), "3 was expected after 2")
  has(message_of({ d <- read_csv("Period,Demand", "001,10", "002,20", "004,30"); pp_index(d$Period, 3) }), "003 was expected after 002")
  has(message_of({ d <- read_csv("Period,Demand", "002,10", "001,20"); pp_index(d$Period, 2) }), "ascending")
})
check("B37 from-to rows and columns keep the same names and cost 90", {
  path <- csv_file("Department,001,002", "001,0,5", "002,4,0", name = "Trips.csv")
  found <- facility_read_file(path, "Trips.csv", facility_layout_tables)
  trips <- facility_read_table(found$trips, "Trips")
  same(trips[[1L]], c("001", "002")); same(names(trips)[-1L], c("001", "002"))
  values <- facility_matrix(trips, "Trips")
  same(sum(values * matrix(c(0, 10, 10, 0), 2L)), 90)
})
check("B37 points 01 and 1 stay two points", {
  for (rows in list(c("Name,X,Y,Load", "01,0,0,5", "1,8,2,6"), c('"Name","X","Y","Load"', '"01",0,0,5', '"1",8,2,6'))) {
    found <- facility_read_file(csv_file(rows, name = "Points.csv"), "Points.csv", facility_location_tables)
    same(facility_read_table(found$points, "Points")$Name, c("01", "1"))
  }
})
check("B37 a code column survives an edit, a download and a second upload", {
  forecasting(csv_file(coded), {
    edit(2L, "Code", "010"); same(rv$data$Code, c("007", "010", "009"))
    edit(1L, "Demand", "11"); same(state()$y, c(11, 20, 30)); same(state()$labels, c("001", "002", "003", "004"))
  }, period = "Period", target = "Demand")
  tables <- NULL
  path <- csv_file("Department,001,002", "001,0,5", "002,4,0", name = "Trips.csv")
  text <- facility_read_file(path, "Trips.csv", facility_layout_tables)$trips
  file <- tempfile(fileext = ".xlsx")
  shiny::testServer(function(input, output, session) facility_source_server(input, output, session, NULL, "facility_layout", facility_layout_tables), {
    session$setInputs(trips = text); file.copy(output$tables_file, file)
  })
  again <- facility_read_table(facility_read_file(file, "again.xlsx", facility_layout_tables)$trips, "Trips")
  same(again[[1L]], c("001", "002")); same(names(again)[-1L], c("001", "002"))
})
check("B37 the inventory reader keeps its codes", {
  items <- inv_read_items(csv_file("Item_code,Demand,Unit_cost", "007,10,1.5", "1.10,20,2"), "data.csv")
  same(items$Item_code, c("007", "1.10")); same(items$Unit_cost, c("1.5", "2"))
})

# ---------------------------------------------------------------- B46
check("B46 periods stored as digits keep their labels and name no missing row", {
  index <- pp_index(c("001", "002", "003"), 3L, ahead = 2L)
  same(index$labels, c("001", "002", "003", "004")); same(index$future, c("004", "005")); lacks(index$note, "NA"); has(index$note, "stored as text")
  forecasting(book("periods"), { same(state()$labels, c("001", "002", "003", "004")); lacks(output$status$html, "NA") }, sheet = "Codes", period = "Period", target = "Demand")
  same(pp_index(c("8", "9", "10"), 3L)$labels, c("8", "9", "10", "11"))
})
check("B46 repeats, gaps and wrong words are still named", {
  has(message_of(pp_index(c("001", "002", "002", "003"), 4L)), "002 appears in rows 2 and 3")
  has(message_of(pp_index(c("001", "002", "004", "005"), 4L)), "003 was expected after 002")
  has(pp_index(c("1", "2", "hata", "4"), 4L)$note, "Row 3 of the period column holds text (hata)")
  lacks(pp_index(c("Jan", "Feb", "Mar"), 3L)$note, "between numbers")
  for (none in list(character(), numeric(), NULL)) same(pp_index(none, 0L)$order, integer())
  forecasting(book("periods"), { has(state(), "002 appears in rows 2 and 3"); has(state(), "cells A3, A4") }, sheet = "Repeat", period = "Period", target = "Demand")
})
check("B46 rows with digit periods can be sorted and added", {
  forecasting(csv_file("Period,Demand", "003,30", "001,10", "002,20"), {
    has(state(), "ascending"); session$setInputs(sort_rows = 1); same(state()$labels, c("001", "002", "003", "004")); same(state()$y, c(10, 20, 30))
    session$setInputs(add_row = 1); same(tail(rv$data$Period, 1L), "004")
  }, period = "Period", target = "Demand")
})

# ---------------------------------------------------------------- B47
check("B47 an empty period is named with its row and cell, and a new value frees the forecast", {
  forecasting(book("periods"), {
    has(state(), "missing in row 2"); has(state(), "periods.xlsx, sheet Middle, cell A3")
    edit(2L, "Period", "2"); same(state()$y, 11:13); same(state()$labels[4L], "4")
  }, sheet = "Middle", period = "Period", target = "Demand")
  forecasting(csv_file("Period,Demand", "1,11", ",12", "3,13"), { has(state(), "missing in row 2"); lacks(state(), "cell"); edit(2L, "Period", "2"); same(state()$y, 11:13) },
    period = "Period", target = "Demand")
})
check("B47 first, last, several and blank-text periods and a header further down", {
  for (case in list(c("FirstCell", "in row 1", "cell A2"), c("LastCell", "in row 3", "cell A4"), c("Many", "in rows 2 and 4", "cells A3, A5"),
                    c("Spaces", "in row 2", "cell A3"), c("Offset", "in row 2", "cell A5"))) {
    forecasting(book("periods"), { has(state(), case[2L]); has(state(), case[3L]) }, sheet = case[1L], period = "Period", target = "Demand")
  }
})
check("B47 the address follows sorting, deleting and added rows", {
  forecasting(book("periods"), {
    session$setInputs(sort_rows = 1); has(state(), "missing in row 3"); has(state(), "cell A3")
    session$setInputs(table_rows_selected = 1L); session$setInputs(delete_rows = 1); session$setInputs(confirm_delete = 1)
    has(state(), "missing in row 2"); has(state(), "cell A3")
    edit(2L, "Period", "4"); session$setInputs(add_row = 1); edit(3L, "Demand", "14"); edit(3L, "Period", "")
    has(state(), "missing in row 3"); lacks(state(), "cell")
  }, sheet = "Middle", period = "Period", target = "Demand")
})
findings_finish()
