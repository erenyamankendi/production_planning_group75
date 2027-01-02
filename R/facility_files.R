# Files for Facility Layout and Facility Location. One Excel file can fill several tables of a section.
# first: what the first column names. fields: the other columns that the table must have. square: rows and columns list the
# same names. linked: these tables of the page always list the same names. fill: value of a new cell.
facility_layout_tables <- list(
  trips = list(sheet = "Trips", names = c("trips", "trip", "flow", "flows", "fromto", "fromtochart"), first = "Department", square = TRUE, linked = TRUE, fill = "0"),
  distances = list(sheet = "Distances", names = c("distances", "distance"), first = "Department", square = TRUE, linked = TRUE, fill = ""),
  centroids = list(sheet = "Coordinates", names = c("coordinates", "centroids", "centroid"), first = "Department", fields = c("X", "Y"), linked = TRUE, fill = ""),
  costs = list(sheet = "Assignment costs", names = c("assignmentcosts", "assignment", "costs", "machinecosts"), first = "Machine"),
  relations = list(sheet = "Relationships", names = c("relationships", "relationship", "relchart", "relationshipchart", "closeness"), first = "Department", square = TRUE))
facility_location_tables <- list(
  factors = list(sheet = "Factors", names = c("factors", "factorrating", "rating"), first = "Factor", fields = "Weight"),
  costs = list(sheet = "Site costs", names = c("sitecosts", "costs", "breakeven"), first = "Site", fields = c("Fixed", "Variable")),
  points = list(sheet = "Points", names = c("points", "existingpoints"), first = "Name", fields = c("X", "Y", "Load")),
  candidates = list(sheet = "Candidates", names = c("candidates", "candidatesites", "sites"), first = "Name", fields = c("X", "Y")))

facility_is_square <- function(data) {
  others <- names(data)[-1L][tolower(trimws(names(data)[-1L])) != "area"]
  labels <- trimws(as.character(data[[1L]]))
  length(others) >= 2L && nrow(data) == length(others) && setequal(labels, trimws(others))
}

# Every table whose form these columns have. X and Y can be the names of two departments or locations and also the two
# axes, so one table can have two forms. The worksheet name or the first column decides between them.
facility_fits <- function(data) {
  if (!is.data.frame(data) || ncol(data) < 3L || !nrow(data)) return(character())
  keys <- tolower(trimws(names(data)))
  machines <- grepl("^(machine|job)", keys[1L])
  cells <- function(columns) { x <- toupper(trimws(unlist(lapply(data[columns], as.character)))); x[!is.na(x) & nzchar(x) & x != "-"] }
  axes <- match(c("x", "y"), keys)
  c(if (facility_is_square(data)) {
      marks <- cells(which(keys != "area")[-1L])
      if (length(marks) && all(marks %in% names(fl_closeness_values))) "relations" else "trips"
    },
    if (!anyNA(axes) && !machines && length(cells(axes)) && !anyNA(suppressWarnings(as.numeric(cells(axes)))))
      if ("load" %in% keys) "points" else if (startsWith(keys[1L], "dep")) "centroids" else "candidates",
    if ("weight" %in% keys) "factors",
    if (all(lengths(facility_cost_columns(names(data))))) "site_costs",
    if (machines) "machine_costs")
}
# The fixed and the variable cost of the sites: known names and names that begin with Fixed or Variable.
facility_cost_columns <- function(headers) lapply(stats::setNames(nm = names(pp_site_cost_columns)), function(field)
  which(pp_header_key(headers) %in% pp_site_cost_columns[[field]] | grepl(pp_likely_parts$site_costs[[field]], pp_header_key(headers))))
facility_named_first <- function(data) grepl("^(name|site|candidate|point|location)", tolower(trimws(names(data)[1L])))

# Recognizes a table by its columns alone. Returns the table name, or "" when nothing fits or two forms fit equally well.
facility_guess_table <- function(data) {
  fits <- facility_fits(data)
  axes <- intersect(fits, c("points", "centroids", "candidates"))
  square <- intersect(fits, c("trips", "relations"))
  if (length(axes) && length(square)) return(if (facility_named_first(data)) axes else "")
  if (length(square)) square else if (length(fits)) fits[1L] else ""
}
facility_section_of <- function(guess) switch(guess, trips = , distances = , centroids = , machine_costs = , relations = "facility_layout",
  points = , candidates = , factors = , site_costs = "facility_location", "")

facility_table_text <- function(data) {
  # Plain digits, so 2000000 is not shown as 2e+06.
  data[] <- lapply(data, function(x) if (is.numeric(x)) ifelse(is.na(x), "", vapply(x, format, character(1), digits = 15, scientific = FALSE, trim = TRUE)) else x)
  paste(utils::capture.output(utils::write.table(data, sep = ",", row.names = FALSE,
  quote = TRUE, qmethod = "double", na = "")), collapse = "\n")
}

# Why a table with this worksheet name cannot fill the table `id`, or an empty text. Only a form that belongs to another
# table counts. Missing columns and names are found by facility_table_problem().
facility_table_conflict <- function(id, data, tables) {
  title <- tables[[id]]$sheet
  fits <- facility_fits(data)
  axes <- c("centroids", "points", "candidates")
  if (id == "costs") {
    if (title == "Site costs") return(if ("site_costs" %in% fits) "" else "Site costs need the columns Site, Fixed and Variable. Assignment costs belong to Facility Layout.")
    if ("site_costs" %in% fits) return("Fixed and variable costs of sites belong to Facility Location, not to Assignment costs.")
    # Machine | X | Y and Worker | X | Y are costs at two locations. Name | X | Y and Department | X | Y are coordinates.
    if (!facility_named_first(data) && !"centroids" %in% fits) fits <- setdiff(fits, "candidates")
    return(if (length(setdiff(fits, c("machine_costs", "trips")))) sprintf("The columns do not fit %s.", title) else "")
  }
  own <- switch(id, trips = , distances = "trips", centroids = , points = , candidates = axes, factors = "factors", relations = "relations")
  if (!length(fits) || any(fits %in% own)) "" else sprintf("The columns do not fit %s.", title)
}

# Puts the columns that a table needs first and under their usual names. They are found by name, so their order in the
# file does not matter. Stops when one is missing or when a name appears twice. The attribute "read_as" names site costs whose
# name is not a known one.
facility_order_columns <- function(data, table) {
  if (is.null(table$fields)) {
    if (tolower(trimws(names(data)[1L])) != tolower(table$first)) names(data)[1L] <- table$first
    return(data)
  }
  # Excel columns with the same name are read as "Site (A)" and "Site (C)".
  plain <- sub(" [(][A-Z]{1,3}[)]$", "", names(data))
  keys <- tolower(trimws(ifelse(plain %in% plain[duplicated(plain)], plain, names(data))))
  found <- lapply(c(table$first, table$fields), function(field) facility_cost_columns(keys)[[field]] %||% which(keys == tolower(field)))
  names(found) <- c(table$first, table$fields)
  needs <- sprintf("The table needs the columns %s.", paste(names(found), collapse = ", "))
  twice <- names(found)[lengths(found) > 1L]
  if (length(twice)) stop(sprintf("the column %s appears more than once. %s", paste(twice, collapse = ", "), needs), call. = FALSE)
  missing <- table$fields[lengths(found[table$fields]) == 0L]
  if (length(missing)) stop(sprintf("the column %s is missing. %s", paste(missing, collapse = ", "), needs), call. = FALSE)
  measures <- unlist(found[table$fields])
  if (!length(found[[1L]])) {
    # Another word for the names, such as Place. It is the first column, or the first column of texts when a number comes first.
    others <- setdiff(seq_along(data), measures)
    found[[1L]] <- if (1L %in% others) 1L else others[vapply(data[others], is.character, logical(1))][1L]
    if (is.na(found[[1L]])) stop(sprintf("the column %s is missing. %s", table$first, needs), call. = FALSE)
  }
  order <- unlist(found)
  read_as <- unlist(lapply(intersect(names(found), names(pp_site_cost_columns)), function(field)
    if (!pp_header_key(names(data)[found[[field]]]) %in% pp_site_cost_columns[[field]]) pp_read_as(names(data)[found[[field]]], field)))
  names(data)[order] <- names(found)
  structure(data[c(order, setdiff(seq_along(data), order))], read_as = read_as)
}

facility_key <- function(x) gsub("[_[:space:]]+", " ", tolower(trimws(x)))
facility_list <- function(x, most = 6L) if (length(x) > most) sprintf("%s and %d more", paste(x[seq_len(most)], collapse = ", "), length(x) - most) else
  sub(", ([^,]*)$", " and \\1", paste(x, collapse = ", "))

# Checks one table of a file with the rules of the calculation, before it replaces the values on the page. Empty cells are
# not an error, because the user can fill them in. Returns the problem as a text and whether cells are still empty.
facility_table_problem <- function(id, text, tables) {
  table <- tables[[id]]
  sheet <- table$sheet
  open <- FALSE
  filled <- function(data, columns, value) {
    empty <- data[columns] == ""
    open <<- open || any(empty)
    data[columns][empty] <- value
    data
  }
  named <- function(names) {
    names <- trimws(names)
    if (any(!nzchar(names))) stop("give every row a name in the first column.", call. = FALSE)
    if (anyDuplicated(names)) stop(sprintf("%s is listed twice. Give every row its own name.", names[duplicated(names)][1L]), call. = FALSE)
  }
  problem <- tryCatch({
    data <- facility_read_table(text, sheet)
    named(data[[1L]])
    if (isTRUE(table$square)) {
      heads <- names(data)[-1L][tolower(names(data)[-1L]) != "area" | id != "relations"]
      if (!setequal(heads, data[[1L]])) {
        rows <- setdiff(data[[1L]], heads); columns <- setdiff(heads, data[[1L]])
        stop(sprintf("the rows and the columns must list the same names (%s).", paste(c(if (length(rows)) paste("only in the rows:", facility_list(rows)),
          if (length(columns)) paste("only in the columns:", facility_list(columns))), collapse = "; ")), call. = FALSE)
      }
    }
    if (id %in% c("trips", "distances")) {
      cells <- as.matrix(data[-1L])
      open <- id == "distances" && any((cells == "" | cells == "-") & outer(data[[1L]], colnames(cells), "!="))
      fl_numbers(facility_matrix(data, sheet, blank = "zero"), sheet)
    } else if (id == "relations") {
      # A missing pair is an empty cell on both sides. Any letter stands in for it here.
      area <- which(tolower(names(data)) == "area")
      if (length(area)) data <- filled(data, area, "1")
      for (i in seq_len(nrow(data))) for (j in seq_len(i - 1L)) {
        a <- match(data[[1L]][j], names(data)); b <- match(data[[1L]][i], names(data))
        if (data[i, a] %in% c("", "-") && data[j, b] %in% c("", "-")) { open <- TRUE; data[i, a] <- "U" }
      }
      fl_relations(data)
    } else if (id == "costs" && sheet == "Assignment costs") {
      open <- any(data[-1L] == "")
      fl_matrix(facility_matrix(data, sheet, allow_m = TRUE, blank = "zero"), sheet)
    } else if (id == "factors") {
      if (ncol(data) < 3L) stop("add a score column with the name of each candidate site.", call. = FALSE)
      data <- filled(data, seq_along(data)[-1L], "1")
      loc_factor_rating(data$Factor, facility_numeric(data$Weight, sheet), vapply(data[-(1:2)], facility_numeric, numeric(nrow(data)), label = sheet) |>
        matrix(nrow(data), dimnames = list(NULL, names(data)[-(1:2)])))
    } else if (id == "costs") {
      data <- filled(data, table$fields, "0")
      loc_break_even(data$Site, facility_numeric(data$Fixed, sheet), facility_numeric(data$Variable, sheet), 0)
    } else {
      data <- filled(data, table$fields, "1")
      points <- data.frame(name = data[[1L]], lapply(stats::setNames(data[table$fields], tolower(table$fields)), facility_numeric, label = sheet))
      loc_points(points, with_load = "Load" %in% table$fields)
    }
    ""
  }, error = function(e) sub(paste0("^", sheet, ": "), "", conditionMessage(e)))
  list(problem = problem, open = open)
}

# Reads every worksheet and returns the text of each table that could be recognized. The worksheet name, the first column,
# the needed columns and the values have to agree. Tables that cannot be used are listed in the attribute "rejected" with
# the reason, and tables with empty cells in the attribute "open".
facility_read_file <- function(path, name, tables) {
  excel <- tolower(tools::file_ext(name)) == "xlsx"
  sheets <- if (excel) readxl::excel_sheets(path) else tools::file_path_sans_ext(basename(name))
  found <- list()
  rejected <- left_out <- open <- read_as <- character()
  own <- if ("trips" %in% names(tables)) "facility_layout" else "facility_location"
  for (sheet in sheets) {
    read <- function(codes = TRUE) pp_read_dataset(path, name, sheet = if (excel) sheet, text_numbers = FALSE, first_is_code = codes)
    key <- gsub("[^a-z]", "", tolower(sheet))
    id <- names(Filter(function(table) if (excel) key %in% table$names else any(startsWith(key, table$names)), tables))[1L]
    # A relationship chart holds letters only, so it is read as text when the reader for numbers refuses it.
    data <- tryCatch(read(), error = function(e) tryCatch(inv_read_items(path, name, if (excel) sheet), error = function(other) e))
    if (!is.data.frame(data) || !nrow(data)) {
      if (!is.na(id) && inherits(data, "error")) rejected <- c(rejected, sprintf("%s: %s", sheet, conditionMessage(data)))
      next
    }
    guess <- facility_guess_table(data)
    if (is.na(id)) {
      if (nzchar(facility_section_of(guess)) && facility_section_of(guess) != own) {
        rejected <- c(rejected, sprintf("%s: this table belongs to %s.", sheet, pp_library_uses[[facility_section_of(guess)]]))
        next
      }
      if (!nzchar(guess) && length(facility_fits(data)) > 1L) {
        rejected <- c(rejected, sprintf("%s: X and Y can be names or coordinates here. Name the %s after its table, for example Trips or Coordinates.", sheet,
          if (excel) "worksheet" else "file"))
        next
      }
      id <- sub("^(site|machine)_costs$", "costs", guess)
      if (identical(id, "trips") && !is.null(found$trips)) id <- "distances"
    }
    if (!id %in% names(tables) || !is.null(found[[id]])) next
    conflict <- facility_table_conflict(id, data, tables)
    if (nzchar(conflict)) { rejected <- c(rejected, sprintf("%s: %s", sheet, conflict)); next }
    left <- attr(data, "pp_left_out")
    ordered <- tryCatch({
      # The first column is read as text. When it is not the column of names, it holds numbers.
      fixed <- facility_order_columns(data, tables[[id]])
      if (!is.null(tables[[id]]$fields) && !identical(fixed[[1L]], data[[1L]])) facility_order_columns(read(codes = FALSE), tables[[id]]) else fixed
    }, error = identity)
    if (inherits(ordered, "error")) { rejected <- c(rejected, sprintf("%s: %s", sheet, conditionMessage(ordered))); next }
    text <- facility_table_text(ordered)
    checked <- facility_table_problem(id, text, tables)
    if (nzchar(checked$problem)) { rejected <- c(rejected, sprintf("%s: %s", sheet, checked$problem)); next }
    if (checked$open) open <- c(open, id)
    read_as <- c(read_as, attr(ordered, "read_as"))
    if (length(left) && nrow(left)) left_out <- c(left_out, sprintf("%s, row %d (%s)", sheet, left$row, left$text))
    found[[id]] <- text
  }
  # Tables that share their names have to list the same ones.
  linked <- intersect(names(Filter(function(table) isTRUE(table$linked), tables)), names(found))
  if (length(linked) > 1L) {
    lists <- lapply(found[linked], function(text) facility_read_table(text, "")[[1L]])
    every <- unique(unlist(lists))
    gaps <- lapply(lists, function(names) setdiff(every, names))
    if (any(lengths(gaps))) {
      sheets_of <- vapply(tables[linked], function(table) table$sheet, character(1))
      rejected <- c(rejected, sprintf("%s: these tables must list the same names, but %s.", facility_list(sheets_of),
        paste(sprintf("%s has no %s", sheets_of[lengths(gaps) > 0L], vapply(gaps[lengths(gaps) > 0L], facility_list, character(1))), collapse = " and ")))
      found[linked] <- NULL
      open <- setdiff(open, linked)
    }
  }
  attr(found, "rejected") <- rejected
  attr(found, "left_out") <- left_out
  attr(found, "read_as") <- read_as
  attr(found, "open") <- open
  found
}

# The same table for another list of names. Known names keep their values, wherever they stand, and take the new spelling.
# lost: names that disappear although the table holds values for them. NULL when the table already lists these names.
facility_rename_rows <- function(text, names, table) {
  data <- tryCatch(facility_read_table(text, table$sheet), error = function(e) NULL)
  if (is.null(data)) return(NULL)
  old <- data[[1L]]
  heads <- if (isTRUE(table$square)) base::names(data)[-1L]
  if (setequal(old, names) && (is.null(heads) || setequal(heads, names))) return(NULL)
  keys <- facility_key(names)
  cells <- as.matrix(data[-1L])
  own <- if (is.null(heads)) matrix(FALSE, nrow(cells), ncol(cells)) else outer(facility_key(old), facility_key(heads), "==")
  used <- nzchar(cells) & cells != "-" & cells != table$fill & !(own & cells == "0")
  gone <- unique(c(old[rowSums(used) > 0L & !facility_key(old) %in% keys], if (!is.null(heads)) heads[colSums(used) > 0L & !facility_key(heads) %in% keys]))
  rows <- match(keys, facility_key(old))
  columns <- if (is.null(heads)) seq_len(ncol(cells)) else match(keys, facility_key(heads))
  fresh <- cells[rows, columns, drop = FALSE]
  blank <- is.na(fresh)
  fresh[blank] <- table$fill
  if (!is.null(heads)) fresh[blank & diag(length(names)) == 1] <- "0"
  new <- data.frame(names, fresh, check.names = FALSE, stringsAsFactors = FALSE)
  names(new) <- c(base::names(data)[1L], if (is.null(heads)) base::names(data)[-1L] else names)
  list(text = facility_table_text(new), lost = gone, added = names[is.na(rows)])
}

# What loading the tables in `found` means for the page. page holds the texts that are there now. A linked table that is not
# in the file has to list the names of the file, so it is rebuilt here and its lost names are reported before anything changes.
facility_load_plan <- function(found, page, tables) {
  linked <- names(Filter(function(table) isTRUE(table$linked), tables))
  given <- intersect(linked, names(found))
  texts <- found[names(found)]
  lost <- added <- list()
  if (length(given)) {
    names <- facility_read_table(found[[given[1L]]], "")[[1L]]
    for (id in setdiff(linked, given)) {
      change <- if (length(page[[id]])) facility_rename_rows(page[[id]], names, tables[[id]])
      if (is.null(change)) next
      texts[[id]] <- change$text
      if (length(change$lost)) lost[[id]] <- change$lost
      if (length(change$added)) added[[id]] <- change$added
    }
  }
  list(texts = texts, lost = lost, added = added, found = found, given = given, names = if (length(given)) names)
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
  waiting <- shiny::reactiveVal(NULL) # A file that would delete values of the page waits for the user's answer.
  sheets <- vapply(tables, function(table) table$sheet, character(1))
  page <- function() stats::setNames(lapply(names(tables), function(id) shiny::isolate(input[[id]])), names(tables))
  first_page <- NULL
  shiny::observe({ if (is.null(first_page)) first_page <<- page() }, priority = 100)
  apply_plan <- function(plan) {
    for (id in names(plan$texts)) shiny::updateTextAreaInput(session, id, value = plan$texts[[id]])
    waiting(NULL)
    loaded(plan)
  }
  resets <- shiny::isolate(if (is.function(reset)) reset())
  shiny::observeEvent({ if (is.function(reset)) reset(); source_file() }, {
    file <- source_file()
    again <- !identical(resets, if (is.function(reset)) reset())
    resets <<- if (is.function(reset)) reset()
    # A file that the user did not want stays out after Reset, too.
    if (again && identical(loaded(), "kept")) return()
    waiting(NULL)
    if (is.null(file)) return(loaded(NULL))
    found <- tryCatch(facility_read_file(file$datapath, file$name, tables), error = function(e) list())
    # After Reset the browser shows the first values again, and the user has just agreed to lose the others.
    plan <- facility_load_plan(found, if (again) first_page else page(), tables)
    if (again || !length(plan$lost)) apply_plan(plan) else { loaded(NULL); waiting(plan) }
  }, ignoreNULL = FALSE)
  # The page may have changed since the question was asked.
  shiny::observeEvent(input$file_apply, { shiny::req(waiting()); apply_plan(facility_load_plan(waiting()$found, page(), tables)) })
  shiny::observeEvent(input$file_keep, { shiny::req(waiting()); waiting(NULL); loaded("kept") })
  refused <- function(found) {
    rejected <- attr(found, "rejected")
    if (length(rejected)) shiny::div(class = "alert alert-warning", sprintf("Not loaded, so the values on the page stay. %s", paste(rejected, collapse = " ")))
  }
  output$file_status <- shiny::renderUI({
    if (is.null(source_file())) return(NULL)
    plan <- waiting()
    if (!is.null(plan)) return(shiny::tagList(shiny::div(class = "alert alert-warning",
      shiny::p(shiny::strong("The file is not loaded yet, because values on the page would be deleted.")),
      shiny::p(sprintf("%s in the file %s %s.", facility_list(sheets[plan$given]), if (length(plan$given) == 1L) "lists" else "list", facility_list(plan$names))),
      shiny::tags$ul(lapply(names(plan$lost), function(id) shiny::tags$li(sprintf("%s is not in the file. Its values for %s would be deleted.", sheets[[id]], facility_list(plan$lost[[id]]))))),
      shiny::p("To keep these values, load a file with the same names, or put all of these tables into one file."),
      shiny::div(class = "pp-inline", shiny::actionButton(session$ns("file_keep"), "Keep the values on the page", class = "btn-primary"),
        shiny::actionButton(session$ns("file_apply"), "Load the file and delete these values"))), refused(plan$found)))
    plan <- loaded()
    if (identical(plan, "kept")) return(shiny::div(class = "alert alert-info", "The file is not loaded. The values on the page stay. To use it, choose it again."))
    found <- names(plan$found)
    rejected <- attr(plan$found, "rejected")
    if (!length(found)) return(if (length(rejected)) refused(plan$found) else shiny::div(class = "alert alert-warning", sprintf(
      "No table of this section was found in the file. Name the worksheets %s.", paste(sheets, collapse = ", "))))
    left <- setdiff(names(tables), c(found, names(plan$texts)))
    changed <- setdiff(names(plan$texts), found)
    left_out <- attr(plan$found, "left_out")
    open <- union(attr(plan$found, "open"), names(plan$added)[vapply(names(plan$added), function(id) tables[[id]]$fill == "", logical(1))])
    shiny::tagList(shiny::div(class = "alert alert-success", sprintf("From the file: %s.", paste(sheets[names(tables) %in% found], collapse = ", ")),
      if (length(left)) sprintf(" Not in the file, so the values on the page stay: %s.", paste(sheets[left], collapse = ", ")),
      if (length(changed)) sprintf(" %s now %s the same names as the file.", facility_list(sheets[changed]), if (length(changed) == 1L) "lists" else "list"),
      if (length(plan$lost)) " Undo below the table brings the deleted values back.",
      if (length(open)) sprintf(" Fill in the highlighted cells: %s.", paste(sheets[names(tables) %in% open], collapse = ", "))), refused(plan$found),
      lapply(attr(plan$found, "read_as"), function(note) shiny::div(class = "alert alert-warning", note)),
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
