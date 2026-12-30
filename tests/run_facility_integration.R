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
    # The From-to chart and CRAFT read the same trips. An empty trip cell counts as 0.
    session$setInputs(`facility_layout-trips` = "Department,A,B,C\nA,0,,5\nB,0,0,0\nC,0,0,0", `facility_layout-distance_source` = "coordinates")
    craft <- layout$craft()
    stopifnot(layout$from_to()$total_cost == 100) # 5 trips x distance 10 x cost 2
    stopifnot(craft$initial_cost == 50, craft$final_cost == 5,
              sum(craft$candidates$selected) == 1, nrow(craft$candidates) == 6)
    stopifnot(location$rating()$ranking$site[1] == "South",
              setequal(location$break_even()$cheapest, c("North", "South")),
              location$load_distance()$scores$score[1] == 7,
              location$single()$rectilinear$cost == 7)

    stopifnot(identical(location$break_even()$ranges$site, c("North", "South")),
              grepl("lowest total cost is 150", paste(output$`facility_location-cheapest`$html, collapse = "")))
    ranges_table <- paste(unlist(output$`facility_location-ranges`), collapse = " ")
    stopifnot(grepl("\"0 to 50\"", ranges_table, fixed = TRUE), grepl("\"50 and above\"", ranges_table, fixed = TRUE))
    # A fractional crossover keeps the first range starting at a plain 0.
    session$setInputs(`facility_location-costs` = "Site,Fixed,Variable\nNorth,0,3\nSouth,100,1.5")
    ranges_table <- paste(unlist(output$`facility_location-ranges`), collapse = " ")
    stopifnot(grepl("\"0 to 66.66667\"", ranges_table, fixed = TRUE), grepl("\"66.66667 and above\"", ranges_table, fixed = TRUE),
              !grepl("0.0000", ranges_table, fixed = TRUE))
    session$setInputs(`facility_location-costs` = "Site,Fixed,Variable\nNorth,0,3\nSouth,100,1")
    session$setInputs(`facility_location-price` = 4)
    stopifnot(grepl("Profit at a price of 4: 4 x 50 - 150 = 50.", paste(output$`facility_location-cheapest`$html, collapse = ""), fixed = TRUE))
    session$setInputs(`facility_layout-trips` = "Department,A,B\nA,0,4\nB,3,0", `facility_layout-distance_source` = "table")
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
    stopifnot(grepl("The optimum is at x = 3 and y = 4", paste(output$`facility_location-median`$html, collapse = ""), fixed = TRUE))
    stopifnot(location$load_distance()$scores$site[1] == "B",
              fit$rectilinear$x == 3, fit$rectilinear$y == 4, fit$euclidean$converged,
              abs(fit$euclidean$cost - 5) < 1e-6)

    session$setInputs(`facility_location-factors` = "Factor,Weight,Only site\nParking,1,8")
    stopifnot(nrow(location$rating()$ranking) == 1L,
              location$rating()$ranking$weighted_score == 8)
  })
  cat("PASS: both Shiny modules recalculate edits, validate, recover, and keep their input state independent.\n")

  # The browser reads each table's behaviour from these attributes.
  attributes_of <- function(ui, id) {
    html <- as.character(ui)
    html <- gsub("&quot;", "'", gsub("\n", " ", html, fixed = TRUE), fixed = TRUE)
    sections <- regmatches(html, gregexpr("<section class=\"facility-editor\"[^>]*>.*?</section>", html, perl = TRUE))[[1L]]
    found <- sections[grepl(paste0("<textarea id=\"", id, "\""), sections, fixed = TRUE)]
    stopifnot(length(found) == 1L)
    sub(">.*", "", found)
  }
  has <- function(tag, ...) stopifnot(all(vapply(c(...), grepl, logical(1), x = tag, fixed = TRUE)))
  layout <- facility_layout_ui("l")
  for (id in c("l-trips", "l-distances", "l-centroids")) has(attributes_of(layout, id), 'data-group="l-departments"', 'data-row="department"')
  for (id in c("l-trips", "l-distances", "l-relations")) has(attributes_of(layout, id), 'data-square="yes"')
  has(attributes_of(layout, "l-relations"), 'data-numbers="no"', 'data-extra="Area"', 'data-allow="A E I O U X"')
  # New departments start without trips, but a missing distance must be entered.
  has(attributes_of(layout, "l-trips"), 'data-fill="0"', 'data-blank="all"')
  has(attributes_of(layout, "l-distances"), 'data-fill=""', 'data-blank="diagonal"')
  has(attributes_of(layout, "l-costs"), 'data-column="location"', 'data-allow="M"', "data-locked=\"['Machine']\"")
  location <- facility_location_ui("s")
  has(attributes_of(location, "s-factors"), 'data-column="site"', "data-locked=\"['Factor','Weight']\"")
  costs <- attributes_of(location, "s-costs")
  has(costs, 'data-row="site"', "data-locked=\"['Site','Fixed','Variable']\"")
  stopifnot(!grepl("data-column", costs, fixed = TRUE), !grepl("data-group", costs, fixed = TRUE))
  cat("PASS input tables declare shared departments, fixed columns and the entries they add.\n")
})
