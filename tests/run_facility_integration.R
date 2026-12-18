# Exercise live Shiny input changes across both Assignment 4 modules.
local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  app <- dirname(dirname(normalizePath(script)))
  version <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1L]][1L], sep = ".")
  .libPaths(c(file.path(dirname(app), ".R-library"),
              file.path(Sys.getenv("USERPROFILE"), "AppData", "Local", "R", "win-library", version),
              .libPaths()))
  for (file in list.files(file.path(app, "R"), pattern = "[.]R$", full.names = TRUE))
    sys.source(file, envir = environment())

  server <- function(input, output, session) {
    layout <- facility_layout_server("facility_layout")
    location <- facility_location_server("facility_location")
  }
  shiny::testServer(server, {
    session$setInputs(
      `facility_layout-trips` = "Department,A,B\nA,0,4\nB,3,0",
      `facility_layout-distances` = "Department,B,A\nB,0,8\nA,5,0",
      `facility_layout-unit_cost` = 2,
      `facility_layout-costs` = "Machine,West,East,North\nSaw,M,4,1\nLathe,2,3,M",
      `facility_layout-centroids` = "Department,X,Y\nA,0,0\nB,1,0\nC,10,0",
      `facility_layout-flow` = "Department,A,B,C\nA,0,0,5\nB,0,0,0\nC,0,0,0",
      `facility_location-factors` = "Factor,Weight,North,South\nLabour,0.6,8,6\nLand,0.4,2,7",
      `facility_location-costs` = "Site,Fixed,Variable\nNorth,0,3\nSouth,100,1",
      `facility_location-volume` = 50,
      `facility_location-points` = "Name,X,Y,Load\nDepot,0,0,3\nStore,3,4,1",
      `facility_location-candidates` = "Name,X,Y\nA,0,0\nB,3,4",
      `facility_location-metric` = "rectilinear"
    )
    from <- layout$from_to()
    stopifnot(from$total_cost == 88, from$cost["A", "B"] == 40, from$cost["B", "A"] == 48)
    matching <- layout$assignment()
    stopifnot(matching$total_cost == 3, sum(matching$assignment$dummy) == 1)
    craft <- layout$craft()
    stopifnot(craft$initial_cost == 50, craft$final_cost == 5,
              sum(craft$candidates$selected) == 1, nrow(craft$candidates) == 6)
    stopifnot(location$rating()$ranking$site[1] == "South",
              setequal(location$break_even()$cheapest, c("North", "South")),
              location$load_distance()$scores$score[1] == 7,
              location$single()$rectilinear$cost == 7)

    session$setInputs(`facility_layout-unit_cost` = 3, `facility_location-volume` = 51,
                      `facility_location-metric` = "euclidean")
    stopifnot(layout$from_to()$total_cost == 132, identical(location$break_even()$cheapest, "South"),
              location$load_distance()$scores$score[1] == 5, layout$assignment()$total_cost == 3)

    # Each module has an input named costs. An invalid routing constraint must
    # only invalidate the assignment, even when the cost comparison is active.
    session$setInputs(`facility_layout-costs` = "Machine,A,B\nX,M,2\nY,M,4")
    stopifnot(inherits(tryCatch(layout$assignment(), error = identity), "error"),
              identical(location$break_even()$cheapest, "South"))
    session$setInputs(`facility_layout-costs` = "Machine\tA\tB\nX\t5\t2\nY\t3\t4")
    stopifnot(layout$assignment()$total_cost == 5)

    # Both geographic methods use the same locations. Changes and validation
    # must reach both, including edits made while a different method is open.
    session$setInputs(`facility_location-points` = "Name,X,Y,Load\nDepot,0,0,-1\nStore,3,4,1")
    stopifnot(inherits(location$single(), "error"), inherits(location$load_distance(), "error"),
              !inherits(location$rating(), "error"))
    session$setInputs(`facility_location-points` = "Name\tX\tY\tLoad\nDepot\t0\t0\t1\nStore\t3\t4\t3")
    fit <- location$single()
    stopifnot(location$load_distance()$scores$site[1] == "B",
              fit$rectilinear$x == 3, fit$rectilinear$y == 4, fit$euclidean$converged,
              abs(fit$euclidean$cost - 5) < 1e-6)

    session$setInputs(`facility_location-factors` = "Factor,Weight,Only site\nParking,1,8")
    stopifnot(nrow(location$rating()$ranking) == 1L,
              location$rating()$ranking$weighted_score == 8, layout$craft()$final_cost == 5)
  })
  cat("PASS: both Shiny modules recalculate edits, validate, recover, and keep their input state independent.\n")
})
