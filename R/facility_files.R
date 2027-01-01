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

# Why a table with this worksheet name or shape cannot fill the table `id`, or an empty text.
# guess comes from the columns; "" means that the columns fit no table for certain.
facility_table_conflict <- function(id, guess, data, tables) {
  title <- tables[[id]]$sheet
  keys <- tolower(trimws(names(data)))
  site_costs <- any(startsWith(keys, "fixed")) && any(startsWith(keys, "variable"))
  if (id == "costs") {
    if (title == "Site costs") return(if (site_costs) "" else "Site costs need the columns Site, Fixed and Variable. Assignment costs belong to Facility Layout.")
    return(if (site_costs) "Fixed and variable costs of sites belong to Facility Location, not to Assignment costs." else
      if (guess %in% c("", "machine_costs", "trips")) "" else sprintf("The columns do not fit %s.", title))
  }
  coordinates <- c("centroids", "points", "candidates")
  fits <- switch(id, trips = , distances = "trips", centroids = , points = , candidates = coordinates, factors = "factors", relations = "relations")
  if (guess %in% c("", fits)) "" else sprintf("The columns do not fit %s.", title)
}

# Reads every worksheet and returns the text of each table that could be recognized. The worksheet name and the
# columns have to agree. Tables that do not belong here are listed in the attribute "rejected" with the reason.
facility_read_file <- function(path, name, tables) {
  excel <- tolower(tools::file_ext(name)) == "xlsx"
  sheets <- if (excel) readxl::excel_sheets(path) else tools::file_path_sans_ext(basename(name))
  found <- list()
  rejected <- left_out <- character()
  own <- if ("trips" %in% names(tables)) "facility_layout" else "facility_location"
  for (sheet in sheets) {
    # A relationship chart holds letters only, so it is read as text when the reader for numbers refuses it.
    data <- tryCatch(pp_read_dataset(path, name, sheet = if (excel) sheet, text_numbers = FALSE), error = function(e)
      tryCatch(inv_read_items(path, name, if (excel) sheet), error = function(e) NULL))
    if (!is.data.frame(data) || !nrow(data)) next
    key <- gsub("[^a-z]", "", tolower(sheet))
    guess <- facility_guess_table(data)
    id <- names(Filter(function(table) if (excel) key %in% table$names else any(startsWith(key, table$names)), tables))[1L]
    if (is.na(id)) {
      if (nzchar(facility_section_of(guess)) && facility_section_of(guess) != own) {
        rejected <- c(rejected, sprintf("%s: this table belongs to %s.", sheet, pp_library_uses[[facility_section_of(guess)]]))
        next
      }
      id <- sub("^(site|machine)_costs$", "costs", guess)
      if (identical(id, "trips") && !is.null(found$trips)) id <- "distances"
    }
    if (id %in% names(tables)) {
      conflict <- facility_table_conflict(id, guess, data, tables)
      if (nzchar(conflict)) { rejected <- c(rejected, sprintf("%s: %s", sheet, conflict)); next }
    }
    if (!id %in% names(tables) || !is.null(found[[id]])) next
    if (!tolower(names(data)[1L]) %in% tolower(tables[[id]]$first)) names(data)[1L] <- tables[[id]]$first
    if (id == "costs" && identical(tables$costs$first, "Site")) {
      names(data) <- sub("^fixed.*", "Fixed", sub("^variable.*", "Variable", names(data), ignore.case = TRUE), ignore.case = TRUE)
    }
    left <- attr(data, "pp_left_out")
    if (length(left) && nrow(left)) left_out <- c(left_out, sprintf("%s, row %d (%s)", sheet, left$row, left$text))
    found[[id]] <- facility_table_text(data)
  }
  attr(found, "rejected") <- rejected
  attr(found, "left_out") <- left_out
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
    loaded(list(tables = names(found), rejected = attr(found, "rejected"), left_out = attr(found, "left_out")))
  }, ignoreNULL = FALSE)
  output$file_status <- shiny::renderUI({
    if (is.null(source_file())) return(NULL)
    found <- loaded()$tables
    rejected <- loaded()$rejected
    refused <- if (length(rejected)) shiny::div(class = "alert alert-warning", sprintf("Not loaded, so the values on the page stay. %s", paste(rejected, collapse = " ")))
    if (!length(found)) return(if (length(rejected)) refused else shiny::div(class = "alert alert-warning", sprintf(
      "No table of this section was found in the file. Name the worksheets %s.", paste(sheets, collapse = ", "))))
    left <- setdiff(names(tables), found)
    left_out <- loaded()$left_out
    shiny::tagList(shiny::div(class = "alert alert-success", sprintf("From the file: %s.", paste(sheets[names(tables) %in% found], collapse = ", ")),
      if (length(left)) sprintf(" Not in the file, so the values on the page stay: %s.", paste(sheets[left], collapse = ", "))), refused,
      if (length(left_out)) shiny::p(class = "help-block", sprintf("Rows not imported, because they look like a total or a note: %s.", paste(left_out, collapse = "; "))))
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
