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
})
