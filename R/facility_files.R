# Files for Facility Layout and Facility Location. One Excel file can fill several tables of a section.
facility_layout_tables <- list(
  trips = list(sheet = "Trips", names = c("trips", "trip", "flow", "flows", "fromto", "fromtochart"), first = "Department"),
  distances = list(sheet = "Distances", names = c("distances", "distance"), first = "Department"),
  centroids = list(sheet = "Coordinates", names = c("coordinates", "centroids", "centroid"), first = "Department"),
  costs = list(sheet = "Assignment costs", names = c("assignmentcosts", "assignment", "costs", "machinecosts"), first = "Machine"),
  relations = list(sheet = "Relationships", names = c("relationships", "relationship", "relchart", "relationshipchart", "closeness"), first = "Department"))
facility_location_tables <- list(
  factors = list(sheet = "Factors", names = c("factors", "factorrating", "rating"), first = "Factor"),
  costs = list(sheet = "Site costs", names = c("sitecosts", "costs", "breakeven"), first = "Site"),
  points = list(sheet = "Points", names = c("points", "existingpoints"), first = "Name"),
  candidates = list(sheet = "Candidates", names = c("candidates", "candidatesites", "sites"), first = "Name"))

facility_is_square <- function(data) {
  others <- names(data)[-1L][tolower(trimws(names(data)[-1L])) != "area"]
  labels <- trimws(as.character(data[[1L]]))
  length(others) >= 2L && nrow(data) == length(others) && setequal(labels, trimws(others))
}

# Recognizes a table by its columns. Returns the table name, or "" when nothing fits.
facility_guess_table <- function(data) {
  if (!is.data.frame(data) || ncol(data) < 3L || !nrow(data)) return("")
  keys <- tolower(trimws(names(data)))
  if (facility_is_square(data)) {
    cells <- toupper(trimws(unlist(lapply(data[-1L][keys[-1L] != "area"], as.character))))
    cells <- cells[!is.na(cells) & nzchar(cells) & cells != "-"]
    return(if (length(cells) && all(cells %in% names(fl_closeness_values))) "relations" else "trips")
  }
  if (all(c("x", "y") %in% keys)) return(if ("load" %in% keys) "points" else if (startsWith(keys[1L], "dep")) "centroids" else "candidates")
  if ("weight" %in% keys) return("factors")
  if (any(startsWith(keys, "fixed")) && any(startsWith(keys, "variable"))) return("site_costs")
  if (grepl("^(machine|job)", keys[1L])) return("machine_costs")
  ""
}
facility_section_of <- function(guess) switch(guess, trips = , distances = , centroids = , machine_costs = , relations = "facility_layout",
  points = , candidates = , factors = , site_costs = "facility_location", "")

facility_table_text <- function(data) {
  # Plain digits, so 2000000 is not shown as 2e+06.
  data[] <- lapply(data, function(x) if (is.numeric(x)) ifelse(is.na(x), "", vapply(x, format, character(1), digits = 15, scientific = FALSE, trim = TRUE)) else x)
  paste(utils::capture.output(utils::write.table(data, sep = ",", row.names = FALSE,
  quote = TRUE, qmethod = "double", na = "")), collapse = "\n")
}

# Reads every worksheet and returns the text of each table that could be recognized.
facility_read_file <- function(path, name, tables) {
  excel <- tolower(tools::file_ext(name)) == "xlsx"
  sheets <- if (excel) readxl::excel_sheets(path) else tools::file_path_sans_ext(basename(name))
  found <- list()
  for (sheet in sheets) {
    # A relationship chart holds letters only, so it is read as text when the reader for numbers refuses it.
    data <- tryCatch(pp_read_dataset(path, name, sheet = if (excel) sheet, text_numbers = FALSE), error = function(e)
      tryCatch(inv_read_items(path, name, if (excel) sheet), error = function(e) NULL))
    if (!is.data.frame(data) || !nrow(data)) next
    key <- gsub("[^a-z]", "", tolower(sheet))
    id <- names(Filter(function(table) if (excel) key %in% table$names else any(startsWith(key, table$names)), tables))[1L]
    if (is.na(id)) {
      id <- sub("^(site|machine)_costs$", "costs", facility_guess_table(data))
      if (identical(id, "trips") && !is.null(found$trips)) id <- "distances"
    }
    if (!id %in% names(tables) || !is.null(found[[id]])) next
    if (!tolower(names(data)[1L]) %in% tolower(tables[[id]]$first)) names(data)[1L] <- tables[[id]]$first
    if (id == "costs" && identical(tables$costs$first, "Site")) {
      names(data) <- sub("^fixed.*", "Fixed", sub("^variable.*", "Variable", names(data), ignore.case = TRUE), ignore.case = TRUE)
    }
    found[[id]] <- facility_table_text(data)
  }
  found
}

# The Data source box shown at the top of both sections.
facility_source_ui <- function(ns, tables) {
  sheets <- vapply(tables, function(table) table$sheet, character(1))
  shiny::div(class = "pp-panel pp-source-bar",
    shiny::selectInput(ns("library_file"), "Data source", c("Values in the tables below" = ""), selectize = FALSE),
    pp_more("Add another file", shiny::fileInput(ns("file"), NULL, accept = c(".xlsx", ".csv"))),
    shiny::div(class = "pp-source-end", if (inv_excel_available()) shiny::downloadLink(ns("tables_file"), "Download these tables (Excel)"),
      pp_help("Use the download as a template or to keep your values. One Excel file can fill every table of this section.",
        paste0("Worksheet names: ", paste(sheets, collapse = ", "), ". A CSV file fills one table."))),
    shiny::uiOutput(ns("file_status"), class = "pp-source-data"))
}

facility_source_server <- function(input, output, session, library, use, tables, reset = NULL) {
  source_file <- pp_source_server(input, session, library, use, empty = "Values in the tables below")
  loaded <- shiny::reactiveVal(NULL)
  sheets <- vapply(tables, function(table) table$sheet, character(1))
  shiny::observeEvent({ if (is.function(reset)) reset(); source_file() }, {
    file <- source_file()
    if (is.null(file)) return(loaded(NULL))
    found <- tryCatch(facility_read_file(file$datapath, file$name, tables), error = function(e) list())
    for (id in names(found)) shiny::updateTextAreaInput(session, id, value = found[[id]])
    loaded(names(found))
  }, ignoreNULL = FALSE)
  output$file_status <- shiny::renderUI({
    if (is.null(source_file())) return(NULL)
    found <- loaded()
    if (!length(found)) return(shiny::div(class = "alert alert-warning", sprintf(
      "No table of this section was found in the file. Name the worksheets %s.", paste(sheets, collapse = ", "))))
    left <- setdiff(names(tables), found)
    shiny::div(class = "alert alert-success", sprintf("From the file: %s.", paste(sheets[names(tables) %in% found], collapse = ", ")),
      if (length(left)) sprintf(" Not in the file, so the values on the page stay: %s.", paste(sheets[left], collapse = ", ")))
  })
  output$tables_file <- shiny::downloadHandler(filename = paste0(gsub("_", "-", use), "-tables.xlsx"), content = function(file) {
    data <- lapply(names(tables), function(id) tryCatch({
      table <- facility_read_table(input[[id]], sheets[[id]])
      # The first column holds names, so 001 is written as text. The other columns hold measures or marks such as M.
      table[-1L] <- lapply(table[-1L], function(x) {
        values <- suppressWarnings(as.numeric(x))
        if (any(nzchar(x)) && !any(nzchar(x) & is.na(values))) values else x
      })
      table
    }, error = function(e) NULL))
    names(data) <- sheets
    writexl::write_xlsx(Filter(Negate(is.null), data), file)
  })
  source_file
}
