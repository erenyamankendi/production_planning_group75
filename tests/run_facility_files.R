# CORELAP, facility files and the method opened from Compare methods, checked against solved course questions.
local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  app <- dirname(dirname(normalizePath(script)))
  suppressPackageStartupMessages(library(shiny))
  for (file in list.files(file.path(app, "R"), full.names = TRUE)) sys.source(file, envir = globalenv())

  chart <- fl_relations(facility_read_table("D,R,M,W,P,S\nR,,E,O,U,I\nM,,,A,U,O\nW,,,,X,U\nP,,,,,E\nS,,,,,", "Chart"))
  result <- fl_corelap(chart$letters)
  stopifnot(identical(result$tcr$TCR, c(14, 16, 12, 10, 14)), identical(result$order, c("M", "W", "R", "S", "P")),
            fl_adjacency(chart$letters, result$positions)$score == 100)
  cat("PASS CORELAP gives the TCR values and the order of worksheet problem 10\n")
  tie <- fl_relations(facility_read_table("D,Area,A,B,C\nA,10,,E,O\nB,30,,,O\nC,20,,,", "Chart"))
  stopifnot(fl_corelap(tie$letters, tie$area)$order[1] == "B", fl_corelap(tie$letters)$order[1] == "A")
  cat("PASS a TCR tie goes to the larger area\n")
  # Seven departments of the instructor's slide: areas set the block sizes, no blocks overlap.
  slide <- fl_relations(facility_read_table(paste("D,Area,D1,D2,D3,D4,D5,D6,D7", "D1,12000,,E,O,I,O,U,U", "D2,8000,,,U,E,I,I,U", "D3,6000,,,,U,U,O,U",
    "D4,12000,,,,,I,U,U", "D5,8000,,,,,,A,I", "D6,12000,,,,,,,E", "D7,12000,,,,,,,", sep = "\n"), "Chart"))
  plan <- fl_corelap(slide$letters, slide$area)
  two <- utils::combn(7L, 2L)
  walls <- fl_wall(plan$positions[two[1L, ], 1L] - plan$positions[two[2L, ], 1L], plan$positions[two[1L, ], 2L] - plan$positions[two[2L, ], 2L],
                   plan$side[two[1L, ]], plan$side[two[2L, ]])
  stopifnot(all(walls >= 0), isTRUE(all.equal(unname(plan$side^2 / plan$side[1L]^2), slide$area / slide$area[1L])))
  # The two layouts of the slide score 125 and 133.
  score <- function(pairs) sum(fl_adjacency_values[slide$letters[do.call(rbind, strsplit(pairs, "-"))]])
  stopifnot(score(c("D6-D5", "D1-D2", "D2-D4", "D6-D7", "D2-D6", "D2-D5", "D4-D5", "D1-D3", "D3-D7", "D1-D7", "D1-D6")) == 125,
            score(c("D5-D6", "D1-D2", "D2-D4", "D6-D7", "D1-D4", "D2-D5", "D2-D6", "D4-D5", "D5-D7", "D1-D3", "D3-D4")) == 133)
  cat("PASS block sizes follow the areas and the score values match the slide\n")
  for (bad in c("D,A,B\nA,,\nB,,", "D,A,B\nA,,E\nB,O,", "D,A,B\nA,,Z\nB,,"))
    stopifnot(inherits(tryCatch(fl_relations(facility_read_table(bad, "Chart")), error = identity), "error"))

  # Book example 11.4: 3,050 at the start and 2,715 after the first exchange (A and C).
  d <- c("A", "B", "C", "D")
  trips <- data.frame(Department = d, A = c(NA, 3, 6, 8), B = c(2, NA, 7, 2), C = c(7, 5, NA, 3), D = c(4, 5, 3, NA))
  file <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list(Trips = trips, Coordinates = data.frame(Department = d, X = c(30, 80, 20, 70), Y = c(35, 35, 10, 10)),
    Relationships = data.frame(Department = c("R", "M"), R = NA_character_, M = c("E", NA))), file)
  stopifnot(identical(pp_library_inspect(file, "a.xlsx"), "facility_layout"))
  server <- function(input, output, session) {
    library <- pp_library_create()
    layout <- facility_layout_server("layout", library = library)
  }
  found <- facility_read_file(file, "a.xlsx", facility_layout_tables)
  stopifnot(identical(names(found), c("trips", "centroids", "relations")))
  testServer(server, {
    session$setInputs(`layout-trips` = found$trips, `layout-centroids` = found$centroids, `layout-distance_source` = "coordinates", `layout-unit_cost` = 1)
    first <- layout$craft()$candidates
    stopifnot(layout$from_to()$total_cost == 3050, first$cost[first$iteration == 1] == c(2950, 2715, 3185, 3185, 2735, 2830),
              first$first[first$selected][1] == "A", first$second[first$selected][1] == "C")
  })
  cat("PASS one Excel file fills the layout tables and book example 11.4 matches\n")
  site <- facility_read_file({ path <- tempfile(fileext = ".csv"); writeLines(c("Site,Fixed cost,Variable cost", "Ankara,2000000,900", "Kocaeli,6000000,350"), path); path },
                             "my file.csv", facility_location_tables)
  stopifnot(identical(site$costs, "\"Site\",\"Fixed\",\"Variable\"\n\"Ankara\",\"2000000\",\"900\"\n\"Kocaeli\",\"6000000\",\"350\""))
  cat("PASS a CSV file fills one table with plain digits\n")

  y <- c(200, 250, 175, 186, 225, 285, 305, 190, 210, 240, 260, 230)
  compared <- pp_compare_methods(y, 3L)
  opened <- pp_compare_open("ses", compared$inputs$ses)
  stopifnot(identical(opened$parameter_mode, "auto"), is.null(opened$alpha),
            identical(pp_compare_open("moving_average", compared$inputs$moving_average)$parameter_mode, "auto"),
            identical(pp_compare_open("auto_arima", compared$inputs$auto_arima), compared$inputs$auto_arima))
  cat("PASS the opened method searches its settings again with all periods\n")

  # Workbooks of the Excel test of January 2027. Each block starts with the finding it covers.
  excel_test <- function(name) file.path(app, "tests", "fixtures", "excel_findings", paste0(name, ".xlsx"))
  upload <- function(path) data.frame(name = basename(path), size = 1, type = "", datapath = path)
  # B06: names such as 001 survive two rounds of download and upload.
  file <- excel_test("layout")
  for (round in 1:3) {
    found <- facility_read_file(file, "layout.xlsx", facility_layout_tables)
    testServer(facility_layout_server, {
      session$setInputs(trips = found$trips, distances = found$distances, centroids = found$centroids, distance_source = "table",
        costs = "Machine,A,B\nM1,M,2\nM2,3,4", relations = "Department,001,002\n001,,E\n002,,", unit_cost = 1)
      stopifnot(from_to()$total_cost == 70, identical(rownames(from_to()$cost), c("001", "002")))
      file <<- tempfile(fileext = ".xlsx"); file.copy(output$tables_file, file)
    })
    trips <- readxl::read_excel(file, sheet = "Trips")
    stopifnot(identical(trips$Department, c("001", "002")), identical(names(trips), c("Department", "001", "002")), is.numeric(trips$`001`),
              identical(readxl::read_excel(file, sheet = "Assignment costs")$A, c("M", "3")))
  }
  file <- excel_test("loc")
  for (round in 1:3) {
    found <- facility_read_file(file, "loc.xlsx", facility_location_tables)
    testServer(facility_location_server, {
      session$setInputs(points = found$points, candidates = found$candidates, metric = "rectilinear")
      file <<- tempfile(fileext = ".xlsx"); file.copy(output$tables_file, file)
    })
    for (sheet in c("Points", "Candidates")) {
      table <- readxl::read_excel(file, sheet = sheet)
      stopifnot(identical(table$Name, c("001", "002")), is.numeric(table$X))
    }
  }
  cat("PASS B06 downloaded facility tables keep names such as 001 and can be uploaded again\n")
  # B14: a cost table of the other section is refused with the reason and the values on the page stay.
  site <- facility_read_file(excel_test("costs2"), "costs2.xlsx", facility_layout_tables)
  machine <- facility_read_file(excel_test("costs"), "costs.xlsx", facility_location_tables)
  stopifnot(!length(names(site)), grepl("Site costs: this table belongs to Facility Location", attr(site, "rejected")),
            !length(names(machine)), grepl("Assignment costs: this table belongs to Facility Layout", attr(machine, "rejected")),
            identical(names(facility_read_file(excel_test("costs2"), "costs2.xlsx", facility_location_tables)), "costs"),
            identical(names(facility_read_file(excel_test("costs"), "costs.xlsx", facility_layout_tables)), "costs"))
  # The general name Costs fits both sections, so the columns decide. Valid tables of the same file are still read.
  mixed <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list(Costs = data.frame(Site = c("S1", "S2"), Fixed = 1:2, Variable = 3:4),
    Trips = data.frame(Department = c("A", "B"), A = c(0, 4), B = c(3, 0)), Distances = data.frame(Name = c("A", "B"), X = 1:2, Y = 1:2)), mixed)
  layout_part <- facility_read_file(mixed, "mixed.xlsx", facility_layout_tables)
  location_part <- facility_read_file(mixed, "mixed.xlsx", facility_location_tables)
  stopifnot(identical(names(layout_part), "trips"), length(attr(layout_part, "rejected")) == 2L, "costs" %in% names(location_part))
  for (case in list(list(facility_layout_server, "costs2", "Facility Location"), list(facility_location_server, "costs", "Facility Layout"))) {
    testServer(case[[1L]], {
      session$setInputs(file = upload(excel_test(case[[2L]])))
      stopifnot(grepl("Not loaded, so the values on the page stay", output$file_status$html), grepl(case[[3L]], output$file_status$html))
    })
  }
  stopifnot(identical(names(facility_read_file(excel_test("layoutNum"), "layoutNum.xlsx", facility_layout_tables)), "trips"))
  cat("PASS B14 cost tables of the other facility section are refused and valid worksheets are still read\n")
})
