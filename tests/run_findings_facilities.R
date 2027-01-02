# Findings B32, B38, B39, B40, B41 and B52: facility layout and location. Run from any folder: Rscript tests/run_findings_facilities.R
# The browser part of B32 is in tests/browser/findings.test.js.
source(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])), "findings_helper.R"))
where <- findings_app()

workbook <- function(..., name = "tables.xlsx") {
  folder <- tempfile("findings-"); dir.create(folder)
  path <- file.path(folder, name)
  writexl::write_xlsx(list(...), path)
  path
}
frame <- function(...) data.frame(..., check.names = FALSE, stringsAsFactors = FALSE)
layout_of <- function(path) facility_read_file(path, basename(path), facility_layout_tables)
location_of <- function(path) facility_read_file(path, basename(path), facility_location_tables)
rejected <- function(found) paste(attr(found, "rejected"), collapse = " ")
square <- function(text) facility_matrix(facility_read_table(text, "table"), "table", allow_m = TRUE, blank = "zero")
# The same table as a worksheet and as a CSV file.
both <- function(sheet, ..., lines) list(xlsx = do.call(workbook, stats::setNames(list(frame(...)), sheet)), csv = csv_file(lines, name = paste0(sheet, ".csv")))

# ---- B32: a file with a part of the linked tables does not delete values without a question ----
departments <- c("Receiving", "Machining", "Assembly", "Shipping")
start_page <- list(
  trips = "Department,Receiving,Machining,Assembly,Shipping\nReceiving,0,40,2,0\nMachining,2,0,26,5\nAssembly,0,3,0,32\nShipping,0,0,1,0",
  distances = "Department,Receiving,Machining,Assembly,Shipping\nReceiving,0,123,10,10\nMachining,30,0,20,20\nAssembly,10,20,0,20\nShipping,10,20,20,0",
  centroids = "Department,X,Y\nReceiving,0,0\nMachining,20,10\nAssembly,0,10\nShipping,10,0",
  costs = "Machine,A,B\nM1,1,2\nM2,3,4", relations = "Department,R,M\nR,,E\nM,,")
# Runs the page with a browser that takes over the texts that the server sends. page() gives the texts on the page.
layout_page <- function(code, tables = start_page) {
  seen <- new.env()
  code <- substitute(code); caller <- parent.frame()
  shiny::testServer(facility_layout_server, session = recording_session(seen), {
    browser <- function() {
      for (id in names(tables)) { value <- get0(id, seen, inherits = FALSE); if (!is.null(value)) { rm(list = id, envir = seen); do.call(session$setInputs, stats::setNames(list(value), id)) } }
    }
    page <- function() stats::setNames(lapply(names(tables), function(id) input[[id]]), names(tables))
    upload <- function(path) { session$setInputs(file = upload_file(path)); browser(); html_of(output$file_status) }
    answer <- function(button) { do.call(session$setInputs, stats::setNames(list(sample.int(1e6, 1)), button)); browser(); html_of(output$file_status) }
    download <- function() { path <- tempfile(fileext = ".xlsx"); file.copy(output$tables_file, path); path }
    do.call(session$setInputs, c(tables, list(distance_source = "table", unit_cost = 1)))
    run_inside(code, c(as.list(caller), list(page = page, upload = upload, answer = answer, download = download, session = session)), environment())
  })
}
partial <- both("Trips", Department = c("A", "B"), A = c(0, 3), B = c(5, 0), lines = c("Department,A,B", "A,0,5", "B,3,0"))
for (type in names(partial)) check(sprintf("B32 a %s file with other departments changes nothing and names the values at risk", type), layout_page({
  cost <- from_to()$total_cost
  text <- upload(partial[[type]])
  same(page(), tables)
  for (part in c("not loaded yet", "Distances", "Coordinates", "Receiving", "Shipping", "A and B")) has(text, part)
  lacks(text, "values on the page stay: Distances")
  same(from_to()$total_cost, cost)
  text <- answer("file_keep")
  has(text, "not loaded"); same(page(), tables); same(from_to()$total_cost, cost)
  saved <- as.data.frame(readxl::read_excel(download(), sheet = "Distances"))
  same(saved[1L, "Machining"], 123)
  same(as.data.frame(readxl::read_excel(download(), sheet = "Coordinates"))$X, c(0, 20, 0, 10))
}))
check("B32 after the user agrees, all linked tables change in one step", layout_page({
  upload(partial$csv)
  text <- answer("file_apply")
  has(text, "From the file: Trips"); has(text, "Undo"); has(text, "Fill in the highlighted cells")
  for (id in c("trips", "distances", "centroids")) same(facility_read_table(page()[[id]], id)[[1L]], c("A", "B"))
  same(names(facility_read_table(page()$distances, "d")), c("Department", "A", "B"))
  same(page()[c("costs", "relations")], tables[c("costs", "relations")])
}))
check("B32 the same names in another order keep every value", layout_page({
  turned <- c(3, 1, 4, 2)
  text <- upload(workbook(Trips = frame(Department = departments[turned], Shipping = c(32, 0, 0, 5), Assembly = c(0, 2, 1, 26), Receiving = c(0, 0, 0, 2), Machining = c(3, 40, 0, 0))))
  has(text, "From the file: Trips"); same(page()[c("distances", "centroids")], tables[c("distances", "centroids")])
  same(from_to()$total_cost, sum(square(tables$trips) * square(tables$distances)))
}))
check("B32 other capitals and spaces are the same name, and the calculation works", layout_page({
  text <- upload(workbook(Trips = frame(Department = c("RECEIVING", "machining", "Assembly ", "Shipping"), RECEIVING = c(0, 2, 0, 0), machining = c(40, 0, 3, 0), Assembly = c(2, 26, 0, 1), Shipping = c(0, 5, 32, 0))))
  lacks(text, "not loaded yet"); same(from_to()$total_cost, sum(square(tables$trips) * square(tables$distances)))
}))
check("B32 a new name is added and nothing is deleted", layout_page({
  trips <- frame(Department = c(departments, "Paint"), Receiving = c(0, 2, 0, 0, 1), Machining = c(40, 0, 3, 0, 1), Assembly = c(2, 26, 0, 1, 1), Shipping = c(0, 5, 32, 0, 1), Paint = 0)
  text <- upload(workbook(Trips = trips))
  has(text, "From the file: Trips"); has(text, "Fill in the highlighted cells: Distances, Coordinates")
  distances <- facility_read_table(page()$distances, "d")
  same(distances[[1L]], c(departments, "Paint")); same(distances[1L, "Machining"], "123"); same(distances[5L, "Paint"], "0"); same(distances[1L, "Paint"], "")
  same(facility_read_table(page()$centroids, "c")$X, c("0", "20", "0", "10", ""))
}))
check("B32 a missing name is a question, too", layout_page({
  text <- upload(workbook(Trips = frame(Department = departments[1:3], Receiving = c(0, 2, 0), Machining = c(40, 0, 3), Assembly = c(2, 26, 0))))
  has(text, "not loaded yet"); has(text, "Shipping"); same(page(), tables)
  answer("file_apply")
  distances <- facility_read_table(page()$distances, "d")
  same(distances[[1L]], departments[1:3]); same(distances[1L, "Machining"], "123")
}))
check("B32 one table of the three is missing", layout_page({
  text <- upload(workbook(Trips = frame(Department = c("A", "B"), A = c(0, 3), B = c(5, 0)), Coordinates = frame(Department = c("A", "B"), X = 1:2, Y = 1:2)))
  has(text, "Distances is not in the file"); lacks(text, "Coordinates is not in the file"); same(page(), tables)
}))
check("B32 a complete file is loaded at once", layout_page({
  text <- upload(workbook(Trips = frame(Department = c("A", "B"), A = c(0, 3), B = c(5, 0)), Distances = frame(Department = c("A", "B"), A = c(NA, 2), B = c(4, NA)),
    Coordinates = frame(Department = c("B", "A"), X = 1:2, Y = 1:2)))
  lacks(text, "not loaded yet"); has(text, "Trips, Distances, Coordinates"); same(from_to()$total_cost, 26)
}))
check("B32 empty tables have nothing to lose", {
  empty <- start_page
  empty$distances <- "Department,Old,Older\nOld,0,\nOlder,,0"; empty$centroids <- "Department,X,Y\nOld,,\nOlder,,"; empty$trips <- "Department,Old,Older\nOld,0,0\nOlder,0,0"
  layout_page({ text <- upload(partial$csv); has(text, "From the file: Trips"); same(facility_read_table(page()$distances, "d")[[1L]], c("A", "B")) }, tables = empty)
})
check("B32 tables of one file with different departments are refused together", layout_page({
  text <- upload(workbook(Trips = frame(Department = c("A", "B"), A = c(0, 3), B = c(5, 0)), Coordinates = frame(Department = c("A", "C"), X = 1:2, Y = 1:2),
    Relationships = frame(Department = c("P", "Q"), P = c(NA, NA), Q = c("E", NA))))
  has(text, "Trips and Coordinates"); has(text, "C"); has(text, "From the file: Relationships")
  same(page()[c("trips", "distances", "centroids")], tables[c("trips", "distances", "centroids")])
}))
check("B32 B06 the layout workbook survives two rounds and costs 70", {
  file <- file.path(where$root, "tests", "fixtures", "excel_findings", "layout.xlsx")
  for (round in 1:3) layout_page({
    text <- upload(file); lacks(text, "not loaded yet")
    same(from_to()$total_cost, 70); same(rownames(from_to()$cost), c("001", "002"))
    file <<- download()
    same(readxl::read_excel(file, sheet = "Trips")$Department, c("001", "002"))
  })
})
check("B32 Reset keeps a loaded file loaded and a refused file out", {
  seen <- new.env(); again <- shiny::reactiveVal(0L)
  shiny::testServer(function(input, output, session) facility_source_server(input, output, session, NULL, "facility_layout", facility_layout_tables, reset = again),
    session = recording_session(seen), {
      do.call(session$setInputs, start_page)
      session$setInputs(file = upload_file(partial$csv)); session$setInputs(file_keep = 1)
      again(1L); session$flushReact()
      has(html_of(output$file_status), "The file is not loaded"); same(is.null(get0("trips", seen, inherits = FALSE)), TRUE)
      other <- csv_file("Department,A,C", "A,0,5", "C,3,0", name = "Trips.csv")
      session$setInputs(file = upload_file(other)); session$setInputs(file_apply = 1)
      again(2L); session$flushReact()
      has(html_of(output$file_status), "From the file: Trips"); has(seen$distances, "C")
    })
})

# ---- B38: departments, sites and locations called X and Y ----
xy <- list(
  costs = both("Assignment costs", Machine = c("A", "B"), X = c(1, 3), Y = c(5, 7), lines = c("Machine,X,Y", "A,1,5", "B,3,7")),
  centroids = both("Coordinates", Department = c("X", "Y"), X = c(3, 4), Y = c(4, 5), lines = c("Department,X,Y", "X,3,4", "Y,4,5")),
  candidates = both("Candidates", Name = c("X", "Y"), X = c(3, 4), Y = c(4, 5), lines = c("Name,X,Y", "X,3,4", "Y,4,5")))
for (type in c("xlsx", "csv")) check(sprintf("B38 X and Y as names reach the right table (%s)", type), {
  found <- layout_of(xy$costs[[type]]); same(names(found), "costs"); same(rejected(found), "")
  same(fl_assignment(square(found$costs))$total_cost, 8)
  found <- layout_of(xy$centroids[[type]]); same(names(found), "centroids"); same(facility_read_table(found$centroids, "c")$X, c("3", "4"))
  found <- location_of(xy$candidates[[type]]); same(names(found), "candidates"); same(facility_read_table(found$candidates, "c")$Y, c("4", "5"))
})
check("B38 a real square table of X and Y stays a from-to chart, also in reverse order", {
  trips <- frame(Department = c("Y", "X"), X = c(3, 0), Y = c(0, 5))
  same(names(layout_of(workbook(Trips = trips, Distances = trips))), c("trips", "distances"))
  same(names(layout_of(workbook(Coordinates = trips))), "centroids")
  same(names(layout_of(workbook(Relationships = frame(Department = c("X", "Y"), X = c(NA, NA), Y = c("E", NA))))), "relations")
  same(names(location_of(workbook(Points = frame(Name = c("X", "Y", "Load"), X = 1:3, Y = 1:3, Load = 1:3)))), "points")
})
check("B38 an empty corner is accepted when the name of the table is clear", {
  found <- layout_of(csv_file(",X,Y", "X,0,5", "Y,3,0", name = "Trips.csv")); same(names(found), "trips"); same(square(found$trips)["X", "Y"], 5)
  found <- layout_of(csv_file(",X,Y", "X,3,4", "Y,4,5", name = "Coordinates.csv")); same(names(found), "centroids")
})
check("B38 a table that can be two things is not placed by chance", {
  for (path in c(workbook(Sheet1 = frame(Department = c("X", "Y"), X = c(3, 4), Y = c(4, 5))), csv_file("Department,X,Y", "X,3,4", "Y,4,5", name = "mine.csv"))) {
    found <- layout_of(path); same(length(names(found)), 0L); has(rejected(found), "names or coordinates")
  }
  # The first column decides where it can.
  same(names(location_of(workbook(Sheet1 = frame(Name = c("X", "Y"), X = c(3, 4), Y = c(4, 5))))), "candidates")
  same(names(layout_of(workbook(Sheet1 = frame(Machine = c("A", "B"), X = c(1, 3), Y = c(5, 7))))), "costs")
  same(pp_library_inspect(xy$centroids$xlsx, "a.xlsx"), "facility_layout"); same(pp_library_inspect(xy$candidates$xlsx, "a.xlsx"), "facility_location")
})
check("B38 a wrongly named worksheet is still refused", {
  points <- frame(Name = c("A", "B"), X = 1:2, Y = 1:2)
  for (sheet in c("Trips", "Distances", "Assignment costs", "Relationships")) {
    found <- layout_of(do.call(workbook, stats::setNames(list(points), sheet)))
    same(length(names(found)), 0L); has(rejected(found), sheet)
  }
  site <- frame(Site = c("A", "B"), Fixed = 1:2, Variable = 1:2)
  has(rejected(layout_of(workbook(`Assignment costs` = site))), "belong to Facility Location"); has(rejected(location_of(workbook(`Site costs` = xy_costs <- frame(Machine = c("A", "B"), X = 1:2, Y = 1:2)))), "Facility Layout")
})

# ---- B39: the columns of Site costs are found by name ----
values <- list(Fixed = c(10, 20), Site = c("A", "B"), Variable = c(3, 4))
site_answer <- function(found) { data <- facility_read_table(found$costs, "Site costs"); result <- loc_break_even(data$Site, as.numeric(data$Fixed), as.numeric(data$Variable), 5)$costs; stats::setNames(result$total_cost, result$site) }
orders <- list(1:3, c(1, 3, 2), c(2, 1, 3), c(2, 3, 1), c(3, 1, 2), c(3, 2, 1))
check("B39 all six column orders give A = 25 and B = 40 in xlsx and csv", for (way in orders) {
  data <- do.call(frame, values[way])
  lines <- c(paste(names(data), collapse = ","), paste(data[[1L]], data[[2L]], data[[3L]], sep = ",")[1:2])
  for (path in c(workbook(`Site costs` = data), csv_file(lines, name = "Site costs.csv"))) {
    found <- location_of(path)
    same(rejected(found), ""); same(names(facility_read_table(found$costs, "s")), c("Site", "Fixed", "Variable"))
    answer <- site_answer(found); same(answer[["A"]], 25); same(answer[["B"]], 40)
  }
})
check("B39 download and a second upload give the same table", {
  found <- location_of(workbook(`Site costs` = do.call(frame, values)))
  file <- tempfile(fileext = ".xlsx")
  shiny::testServer(facility_location_server, { session$setInputs(costs = found$costs); file.copy(output$tables_file, file) })
  same(site_answer(location_of(file)), site_answer(found))
})
check("B39 capitals, spaces, the usual longer names and another word for Site", {
  for (head in c(" fixed ,SITE,variable", "Fixed cost,site,Variable cost", "Fixed,Place,Variable")) {
    answer <- site_answer(location_of(csv_file(head, "10,A,3", "20,B,4", name = "Site costs.csv")))
    same(answer[["A"]], 25); same(answer[["B"]], 40)
  }
  found <- location_of(csv_file("Fixed;Site;Variable", "10,5;001;3", "20;002;4,5", name = "Site costs.csv"))
  same(site_answer(found)[["001"]], 25.5); same(site_answer(found)[["002"]], 42.5)
  same(facility_read_table(location_of(workbook(Points = frame(Load = 1:2, Y = 3:4, Name = c("A", "B"), X = 5:6)))$points, "p")$X, c("5", "6"))
  same(names(facility_read_table(location_of(workbook(Factors = frame(North = c(8, 7), Factor = c("F1", "F2"), Weight = c(0.5, 0.5), South = c(7, 9))))$factors, "f")), c("Factor", "Weight", "North", "South"))
})
check("B39 two Site columns or a missing Fixed column are named and refused", {
  two <- file.path(where$fixtures, "two_sites.xlsx")
  found <- location_of(two); same(length(names(found)), 0L); has(rejected(found), "Site appears more than once")
  found <- location_of(csv_file("Site,Site,Fixed,Variable", "A,B,10,3", "C,D,20,4", name = "Site costs.csv")); same(length(names(found)), 0L); has(rejected(found), "unique")
  found <- location_of(workbook(`Site costs` = frame(Site = c("A", "B"), Variable = 1:2, Note = c("x", "y")))); same(length(names(found)), 0L); has(rejected(found), "Fixed")
})

# ---- B40: a table with an error does not replace the values on the page ----
check("B40 Points without Load and Trips with other columns are refused with the reason", {
  found <- location_of(workbook(Points = frame(Name = c("W", "E"), X = 1:2, Y = 3:4)))
  same(length(names(found)), 0L); has(rejected(found), "Points"); has(rejected(found), "Load")
  found <- layout_of(workbook(Trips = frame(Name = c("W", "E"), Rent = 3:4, Labour = 1:2)))
  same(length(names(found)), 0L); for (part in c("Trips", "W and E", "Rent and Labour")) has(rejected(found), part)
})
check("B40 the page keeps its values and says so, valid tables of the file are loaded", layout_page({
  before <- page()
  text <- upload(workbook(Trips = frame(Name = c("W", "E"), Rent = 3:4, Labour = 1:2), `Assignment costs` = frame(Machine = c("L", "M"), P = 1:2, Q = 3:4)))
  has(text, "From the file: Assignment costs"); has(text, "Not loaded, so the values on the page stay. Trips:")
  same(page()[c("trips", "distances", "centroids", "relations")], before[c("trips", "distances", "centroids", "relations")]); same(assignment()$total_cost, 5)
}))
check("B40 missing and repeated names are refused", {
  has(rejected(location_of(workbook(Points = frame(Name = c("A", "A"), X = 1:2, Y = 3:4, Load = 1:2)))), "A is listed twice")
  has(rejected(location_of(workbook(Candidates = frame(Name = c("A", NA, "C"), X = 1:3, Y = 3:5)))), "name")
  has(rejected(layout_of(workbook(Trips = frame(Department = c("A", "A"), A = 0:1, B = 1:0)))), "listed twice")
  has(rejected(layout_of(workbook(Distances = frame(Department = c("A", "B", "C"), A = 0:2, B = c(1, 0, 1))))), "only in the rows: C")
})
check("B40 a text or a negative number where the calculation needs an amount is refused", {
  has(rejected(layout_of(csv_file("Department,A,B", "A,0,few", "B,3,0", name = "Trips.csv"))), "Trips")
  has(rejected(layout_of(workbook(Distances = frame(Department = c("A", "B"), A = c(0, -3), B = c(5, 0))))), "negative")
  has(rejected(layout_of(workbook(Relationships = frame(Department = c("A", "B"), A = c(NA, "O"), B = c("E", NA))))), "two different letters")
})
check("B40 empty trips, an empty diagonal and one half of the relationships are valid", {
  found <- layout_of(workbook(Trips = frame(Department = c("A", "B", "C"), A = c(NA, 3, NA), B = c(5, NA, 1), C = c(NA, 2, NA)),
    Distances = frame(Department = c("A", "B", "C"), A = c(NA, 3, 4), B = c(5, NA, 1), C = c(1, 2, NA)),
    Relationships = frame(Department = c("A", "B", "C"), A = NA_character_, B = c("E", NA, NA), C = c("O", "U", NA))))
  same(names(found), c("trips", "distances", "relations")); same(rejected(found), ""); same(length(attr(found, "open")), 0L)
  same(fl_relations(facility_read_table(found$relations, "r"))$letters["C", "A"], "O")
})
check("B40 a template with cells to fill in is loaded and the open tables are named", layout_page({
  text <- upload(workbook(Trips = frame(Department = c("A", "B"), A = c(0, 3), B = c(5, 0)), Distances = frame(Department = c("A", "B"), A = c(0, NA), B = c(4, 0)), Coordinates = frame(Department = c("A", "B"), X = 1:2, Y = c(1, NA))))
  has(text, "Fill in the highlighted cells: Distances, Coordinates")
}))

# ---- B41: a click chooses the block that is drawn there ----
blocks <- function(code, relations = "Department,A,B,Area\nA,,E,100\nB,,,1") {
  code <- substitute(code); caller <- parent.frame()
  shiny::testServer(facility_layout_server, {
    session$setInputs(relations = relations)
    corelap_now <- corelap()
    half <- corelap_now$side / 2; at <- corelap_now$positions
    edge <- list(left = min(at[, 1L] - half) - 1, right = max(at[, 1L] + half) + 1, bottom = min(at[, 2L] - half) - 1, top = max(at[, 2L] + half) + 1)
    click <- function(x, y) { session$setInputs(corelap_swap_click = list(x = x, y = y, domain = edge, now = stats::runif(1))); html_of(output$corelap_swap_text) }
    back <- function() session$setInputs(corelap_swap_back = sample.int(1e6, 1))
    run_inside(code, c(as.list(caller), list(click = click, back = back, half = half, at = at, edge = edge, session = session)), environment())
  })
}
chosen <- function(text) { found <- regmatches(text, regexec("([A-Za-z0-9]+) is chosen", text))[[1L]]; if (length(found) == 2L) found[2L] else "none" }
check("B41 the point (0.63324, 0.63324) lies in the large block A", blocks({
  same(abs(0.63324 - at["A", ]) <= half[["A"]], c(TRUE, TRUE)); same(all(abs(0.63324 - at["B", ]) <= half[["B"]]), FALSE)
  same(chosen(click(0.63324, 0.63324)), "A")
}))
check("B41 centre, corner, edge, empty ground and a shared wall", blocks({
  for (name in rownames(at)) {
    for (part in list(c(0, 0), c(0.99, 0.99), c(-0.99, 0.99), c(0.99, 0), c(0, -0.99))) { back(); same(chosen(click(at[name, 1L] + part[1L] * half[[name]], at[name, 2L] + part[2L] * half[[name]])), name) }
  }
  back(); same(chosen(click(edge$left + 0.01, edge$top - 0.01)), "none")
  click(at["A", 1L], at["A", 2L]); same(chosen(click(edge$left + 0.01, edge$top - 0.01)), "A")
  # The wall between A and B belongs to A, which stands first in the table, from either side.
  back(); wall <- at["B", ] - sign(at["B", ] - at["A", ]) * (abs(at["B", ] - at["A", ]) >= half[["A"]]) * half[["B"]]
  same(chosen(click(wall[1L], wall[2L])), "A")
}))
check("B41 two clicks exchange equal blocks, and unequal blocks still may not", {
  blocks({ click(at["A", 1L], at["A", 2L]); click(at["B", 1L], at["B", 2L]); same(own()["A", ], at["A", ]) })
  blocks({
    click(at["P", 1L], at["P", 2L]); click(at["Q", 1L], at["Q", 2L])
    same(unname(own()["P", ]), unname(at["Q", ])); same(unname(own()["Q", ]), unname(at["P", ]))
    # After the exchange the same place holds the other department.
    same(chosen(click(at["P", 1L], at["P", 2L])), "Q")
  }, relations = "Department,P,Q,R,Area\nP,,E,A,5\nQ,,,O,5\nR,,,,9")
})
check("B41 500 random points agree with the drawn squares", {
  set.seed(41)
  relations <- "Department,A,B,C,D,Area\nA,,E,O,I,90\nB,,,A,U,4\nC,,,,O,25\nD,,,,,60"
  plan <- with(fl_relations(facility_read_table(relations, "r")), fl_corelap(letters, area))
  for (i in 1:500) {
    x <- stats::runif(1, min(plan$positions[, 1L]) - 1, max(plan$positions[, 1L]) + 1); y <- stats::runif(1, min(plan$positions[, 2L]) - 1, max(plan$positions[, 2L]) + 1)
    want <- NA_character_
    for (name in rownames(plan$positions)) if (x >= plan$positions[name, 1L] - plan$side[[name]] / 2 && x <= plan$positions[name, 1L] + plan$side[[name]] / 2 &&
        y >= plan$positions[name, 2L] - plan$side[[name]] / 2 && y <= plan$positions[name, 2L] + plan$side[[name]] / 2) { want <- name; break }
    same(facility_block_at(x, y, plan$positions, plan$side), want)
  }
})
check("B41 CRAFT still takes the nearest label and keeps its costs", shiny::testServer(facility_layout_server, {
  do.call(session$setInputs, c(start_page, list(distance_source = "table", unit_cost = 1)))
  edge <- list(left = -5, right = 25, bottom = -5, top = 15)
  press <- function(x, y) { session$setInputs(craft_swap_click = list(x = x, y = y, domain = edge, now = stats::runif(1))); html_of(output$craft_swap_text) }
  same(chosen(press(18, 8)), "Machining"); text <- press(9, 1)
  flow <- square(start_page$trips); centres <- facility_read_table(start_page$centroids, "c"); places <- cbind(as.numeric(centres$X), as.numeric(centres$Y)); rownames(places) <- centres$Department
  places[c("Machining", "Shipping"), ] <- places[c("Shipping", "Machining"), ]
  has(text, format(sum(flow * (abs(outer(places[, 1L], places[, 1L], "-")) + abs(outer(places[, 2L], places[, 2L], "-")))), big.mark = ","))
}))

# ---- B52: break-even ranges do not depend on the unit of the costs ----
check("B52 A is cheapest below 1 and B above 1, also for costs of 1e-13", {
  result <- loc_break_even(c("A", "B"), c(0, 1e-13), c(1e-13, 0), 2)
  same(result$ranges$site, c("A", "B")); same(result$ranges$from, c(0, 1)); same(result$ranges$to, c(1, Inf))
  same(result$crossovers$volume, 1); same(result$crossovers$status, "crossing"); same(result$cheapest, "B")
  same(loc_break_even(c("A", "B"), c(0, 1e-13), c(1e-13, 0), 1)$cheapest, c("A", "B")); same(loc_break_even(c("A", "B"), c(0, 1e-13), c(1e-13, 0), 0.5)$cheapest, "A")
})
check("B52 the unit of the costs changes neither ranges nor crossovers", {
  cases <- list(list(c(30000, 50000, 75000), c(12, 8, 5)), list(c(0, 1, 2), c(2, 1, 0)), list(c(10, 10, 40), c(3, 3, 1)), list(c(10, 20, 30), c(3, 3, 3)), list(c(0.1, 0.2, 0.3), c(0.3, 0.2, 0.1)))
  for (case in cases) {
    base <- loc_break_even(c("A", "B", "C"), case[[1L]], case[[2L]], 5)
    for (factor in c(1e-15, 1e-9, 1e-3, 7, 1e6, 1e12)) {
      other <- loc_break_even(c("A", "B", "C"), case[[1L]] * factor, case[[2L]] * factor, 5)
      same(other$ranges$site, base$ranges$site); same(other$ranges$from, base$ranges$from); same(other$ranges$to[-nrow(other$ranges)], base$ranges$to[-nrow(base$ranges)])
      same(other$cheapest, base$cheapest); same(other$crossovers$status, base$crossovers$status)
    }
  }
})
check("B52 identical lines share a range, parallel lines do not, three lines meet in one point", {
  same(loc_cost_envelope(c("A", "B"), c(5, 5), c(2, 2))$site, "A, B"); same(loc_cost_envelope(c("A", "B"), c(5, 6), c(2, 2))$site, "A")
  same(loc_break_even(c("A", "B"), c(5e-14, 6e-14), c(2, 2), 1)$crossovers$status, "parallel")
  three <- loc_cost_envelope(c("A", "B", "C"), c(0, 1, 2), c(2, 1, 0)); same(three$site, c("A", "C")); same(three$from, c(0, 1))
  three <- loc_cost_envelope(c("A", "B", "C"), c(0.1, 0.2, 0.3), c(0.3, 0.2, 0.1)); same(three$site, c("A", "C")); same(three$from, c(0, 1))
})
check("B52 300 random cases: the range of a volume names its cheapest site", {
  set.seed(52)
  for (i in 1:300) {
    n <- sample(2:5, 1); unit <- 10^sample(-14:9, 1); fixed <- sample(0:30, n, TRUE) * unit; variable <- sample(0:10, n, TRUE) * unit
    ranges <- loc_cost_envelope(LETTERS[seq_len(n)], fixed, variable)
    for (q in c(0.01, stats::runif(4, 0, 30))) {
      row <- ranges[ranges$from <= q & q < ranges$to, ]
      best <- LETTERS[seq_len(n)][loc_equal(fixed + variable * q, min(fixed + variable * q))]
      if (!any(strsplit(row$site, ", ")[[1L]] %in% best)) stop(sprintf("case %d: %s at %g instead of %s", i, row$site, q, paste(best, collapse = ",")))
    }
  }
})

findings_finish()
