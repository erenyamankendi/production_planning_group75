# Files uploaded once in Data Management (or inside a section) and shared by all sections of one session.
# Every section keeps its own active file, so one file may also serve several sections.
pp_library_uses <- c(forecasting = "Forecasting", aggregate = "Aggregate Planning",
                     inventory = "Inventory Planning (item list)", newsvendor = "Inventory Planning (newsvendor)",
                     facility_layout = "Facility Layout", facility_location = "Facility Location")

# Suggest a section from the column names. The user can change the suggestion. Names that only look like those of a section
# count as well, because the section then asks for the column. Another worksheet would give a result for other data.
pp_guess_use <- function(data) {
  if (!is.data.frame(data) || !ncol(data)) return("none")
  columns <- inv_demand_columns(names(data))
  if (columns$exact) return("newsvendor")
  if (pp_likely_items(names(data))) return("inventory")
  if (all(lengths(ap_likely_columns(names(data))[c("demand", "days")]))) return("aggregate")
  # Every form that fits can belong to the same section, also when the table itself is not clear.
  facility <- unique(vapply(c(facility_guess_table(data), facility_fits(data)), facility_section_of, character(1)))
  facility <- facility[nzchar(facility)]
  if (length(facility)) return(facility[1L])
  if (columns$likely) return("newsvendor")
  "forecasting"
}

# Reads a worksheet the way its section will. A relationship chart holds letters only and an item list can hold
# its numbers as text, so these are read as text when the reader for numbers refuses them. Otherwise an error.
pp_library_read <- function(path, name, sheet = NULL) {
  data <- tryCatch(pp_read_dataset(path, name, sheet = sheet), error = identity)
  if (!inherits(data, "error")) return(data)
  text <- tryCatch(inv_read_items(path, name, sheet), error = function(e) NULL)
  if (!is.data.frame(text)) return(data)
  use <- pp_guess_use(text)
  item <- inv_guess_columns(names(text))
  readable <- identical(facility_guess_table(text), "relations") ||
    (use == "inventory" && any(grepl("[0-9]", unlist(text[intersect(names(text), c(item$demand, attr(item, "unclear")$demand))]))))
  if (readable) text else data
}

pp_file_sheets <- function(path, name) {
  if (tolower(tools::file_ext(name)) != "xlsx") return(character())
  tryCatch(readxl::excel_sheets(path), error = function(e) character())
}

# The first worksheet that holds data of this section, else the first one that can be read, else the first one.
pp_pick_sheet <- function(path, name, sheets, use) {
  readable <- NULL
  if (length(sheets) > 1L) for (sheet in sheets) {
    data <- pp_library_read(path, name, sheet)
    if (inherits(data, "error")) next
    if (identical(pp_guess_use(data), use)) return(sheet)
    if (is.null(readable)) readable <- sheet
  }
  if (is.null(readable)) sheets[1L] else readable
}

# The worksheets of a section's file and the one in use: the user's choice for this file, or the suggested one.
# Choices are kept per file, so a worksheet of the same name in another file is not taken as a choice.
pp_sheet_server <- function(input, session, source_file, use, id) {
  chosen <- shiny::reactiveVal(list())
  sheets <- shiny::reactive(if (is.null(source_file())) character() else pp_file_sheets(source_file()$datapath, source_file()$name))
  suggested <- shiny::reactive(if (length(sheets())) pp_pick_sheet(source_file()$datapath, source_file()$name, sheets(), use))
  sheet <- shiny::reactive({
    choice <- if (!is.null(source_file())) chosen()[[source_file()$datapath]]
    if (length(choice) && choice %in% sheets()) choice else suggested()
  })
  shiny::observeEvent(input[[id]], {
    if (!input[[id]] %in% sheets()) return()
    current <- chosen()
    current[[source_file()$datapath]] <- input[[id]]
    chosen(current)
  }, priority = 30)
  list(sheets = sheets, sheet = sheet, ui = function(always = FALSE) {
    if (length(sheets()) > if (always) 0L else 1L)
      shiny::selectInput(session$ns(id), "Excel worksheet", sheets(), shiny::isolate(sheet()))
  })
}

# Why no worksheet of the file can be read, or an empty text.
pp_library_problem <- function(path, name) {
  sheets <- if (tolower(tools::file_ext(name)) == "xlsx") pp_file_sheets(path, name) else NA_character_
  if (!length(sheets)) return("This Excel file could not be opened.")
  problem <- ""
  for (sheet in sheets) {
    data <- pp_library_read(path, name, if (is.na(sheet)) NULL else sheet)
    if (is.data.frame(data) && nrow(data) && ncol(data)) return("")
    if (!nzchar(problem)) problem <- if (inherits(data, "error")) conditionMessage(data) else "The file has no data rows."
  }
  problem
}

pp_library_inspect <- function(path, name) {
  sheets <- if (tolower(tools::file_ext(name)) == "xlsx") pp_file_sheets(path, name) else NA_character_
  for (sheet in sheets) {
    use <- tryCatch(pp_guess_use(pp_library_read(path, name, if (is.na(sheet)) NULL else sheet)), error = function(e) "none")
    if (use != "none") return(use)
  }
  "none"
}

pp_library_create <- function() {
  files <- shiny::reactiveVal(list())
  active <- shiny::reactiveVal(list())
  folder <- tempfile("pp-library-")
  dir.create(folder)
  counter <- 0L
  set_active <- function(use, id) {
    current <- shiny::isolate(active())
    if (!identical(current[[use]], id)) { current[[use]] <- id; active(current) }
    invisible()
  }
  # Adds every row of a fileInput value and returns the new ids.
  add <- function(upload, use = NULL) {
    ids <- character()
    for (i in seq_len(NROW(upload$name))) {
      name <- upload$name[i]
      extension <- tolower(tools::file_ext(name))
      if (!extension %in% c("xlsx", "csv")) {
        shiny::showNotification(sprintf("%s was not added. Use an .xlsx or .csv file.", name), type = "error")
        next
      }
      counter <<- counter + 1L
      id <- paste0("f", counter)
      path <- file.path(folder, paste0(id, ".", extension))
      if (!file.copy(upload$datapath[i], path, overwrite = TRUE)) next
      current <- shiny::isolate(files())
      taken <- vapply(current, function(file) file$name, character(1))
      label <- name; copy <- 2L
      while (label %in% taken) { label <- sprintf("%s (%d).%s", tools::file_path_sans_ext(name), copy, tools::file_ext(name)); copy <- copy + 1L }
      role <- if (is.null(use)) pp_library_inspect(path, name) else use
      current[[id]] <- list(id = id, name = label, datapath = path, use = role, problem = pp_library_problem(path, name))
      files(current)
      if (role != "none" && (!is.null(use) || is.null(shiny::isolate(active())[[role]]))) set_active(role, id)
      ids <- c(ids, id)
    }
    invisible(ids)
  }
  # When a file leaves a section, the next file meant for that section takes its place.
  replace_active <- function(id, uses = names(pp_library_uses)) {
    current <- shiny::isolate(files())
    for (use in uses) if (identical(shiny::isolate(active())[[use]], id)) {
      others <- Filter(function(file) file$use == use && file$id != id, current)
      set_active(use, if (length(others)) others[[1L]]$id else NULL)
    }
  }
  assign_use <- function(id, use) {
    current <- shiny::isolate(files())
    if (is.null(current[[id]]) || !use %in% c("none", names(pp_library_uses)) || current[[id]]$use == use) return(invisible())
    old <- current[[id]]$use
    current[[id]]$use <- use
    files(current)
    if (old != "none") replace_active(id, old)
    if (use != "none") set_active(use, id)
    invisible()
  }
  remove <- function(id) {
    current <- shiny::isolate(files())
    if (is.null(current[[id]])) return(invisible())
    path <- current[[id]]$datapath
    current[[id]] <- NULL
    files(current)
    replace_active(id)
    unlink(path)
    invisible()
  }
  clear <- function() for (id in names(shiny::isolate(files()))) remove(id)
  list(files = files, active = active, add = add, clear = clear, assign = assign_use, activate = set_active, remove = remove,
    file = function(use) {
      id <- active()[[use]]
      if (is.null(id)) NULL else files()[[id]]
    },
    used_in = function(id) {
      hits <- names(Filter(function(value) identical(value, id), active()))
      unname(pp_library_uses[names(pp_library_uses) %in% hits])
    },
    close = function() unlink(folder, recursive = TRUE))
}

# "Data source" picker of one section: a file from Data Management or a file added here.
pp_source_ui <- function(ns, empty = "No file selected", upload = "file", select = "library_file",
                         label = "Data source", upload_label = "Add another file (Excel or CSV)") {
  shiny::tagList(
    shiny::selectInput(ns(select), label, stats::setNames("", empty), selectize = FALSE),
    shiny::fileInput(ns(upload), upload_label, accept = c(".xlsx", ".csv")))
}

# Returns the section's current file as list(name, datapath), like a fileInput value, or NULL.
pp_source_server <- function(input, session, library, use, empty = "No file selected",
                             upload = "file", select = "library_file") {
  if (is.null(library)) return(shiny::reactive(input[[upload]]))
  shiny::observe({
    files <- library$files()
    ids <- vapply(files, function(file) file$id, character(1))
    labels <- vapply(files, function(file) file$name, character(1))
    first <- vapply(files, function(file) file$use == use, logical(1))
    order <- c(which(first), which(!first))
    id <- library$active()[[use]]
    shiny::updateSelectInput(session, select,
      choices = c(stats::setNames("", empty), stats::setNames(unname(ids[order]), labels[order])),
      selected = if (is.null(id)) "" else id)
  })
  shiny::observeEvent(input[[select]], {
    id <- input[[select]]
    if (!nzchar(id)) library$activate(use, NULL)
    else if (id %in% names(library$files())) library$activate(use, id)
  }, ignoreInit = TRUE)
  shiny::observeEvent(input[[upload]], library$add(input[[upload]], use))
  # A reactive value changes only when this section's own file changes, not when another file is added.
  current <- shiny::reactiveVal(NULL)
  shiny::observe({
    file <- library$file(use)
    current(if (is.null(file)) NULL else file[c("name", "datapath")])
  }, priority = 20)
  current
}

pp_library_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(shiny::h3("Data Management"), shiny::div(class = "pp-panel",
    shiny::h4("Your files", pp_extra_mark()),
    shiny::p("Upload every file you will work with today. The app suggests a section for each one, and you can change it."),
    shiny::fileInput(ns("files"), "Excel (.xlsx) or CSV files", multiple = TRUE, accept = c(".xlsx", ".csv"),
                     placeholder = "No file selected", width = "420px"),
    shiny::uiOutput(ns("file_list")), shiny::uiOutput(ns("clear_ui")),
    shiny::p(class = "help-block", "A section uses one file at a time. If two files belong to the same section, switch between them under Data source in that section.")))
}

pp_library_server <- function(id, library) {
  shiny::moduleServer(id, function(input, output, session) {
    watched <- character()
    shiny::observeEvent(input$files, library$add(input$files))
    shiny::observe({
      for (id in setdiff(names(library$files()), watched)) local({
        file_id <- id
        shiny::observeEvent(input[[paste0("use_", file_id)]],
          library$assign(file_id, input[[paste0("use_", file_id)]]), ignoreInit = TRUE)
        shiny::observeEvent(input[[paste0("remove_", file_id)]], library$remove(file_id), ignoreInit = TRUE)
        watched <<- c(watched, file_id)
      })
    })
    output$clear_ui <- shiny::renderUI(if (length(library$files()))
      shiny::actionButton(session$ns("clear"), "Remove all files", class = "btn-sm"))
    shiny::observeEvent(input$clear, shiny::showModal(shiny::modalDialog(title = "Remove all files?",
      "The files leave every section. The files on your computer do not change.",
      footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::actionButton(session$ns("clear_yes"), "Remove all", class = "btn-danger")))))
    shiny::observeEvent(input$clear_yes, { shiny::removeModal(); library$clear() })
    output$file_list <- shiny::renderUI({
      files <- library$files()
      if (!length(files)) return(shiny::p(class = "help-block", "No files yet."))
      choices <- c(stats::setNames(names(pp_library_uses), pp_library_uses), "Not used yet" = "none")
      # On a narrow screen the rows become blocks (app-shell.css). The roles keep them a table for screen readers.
      shiny::tags$table(class = "table pp-files pp-file-rows", role = "table",
        shiny::tags$thead(role = "rowgroup", shiny::tags$tr(role = "row", shiny::tags$th(scope = "col", role = "columnheader", "File"),
          shiny::tags$th(scope = "col", role = "columnheader", "Use in"),
          shiny::tags$th(scope = "col", role = "columnheader", shiny::tags$span(class = "sr-only", "Remove")))),
        shiny::tags$tbody(role = "rowgroup", lapply(unname(files), function(file) shiny::tags$tr(role = "row",
          shiny::tags$th(scope = "row", role = "rowheader", file$name, if (nzchar(file$problem)) shiny::div(class = "pp-file-problem", file$problem)),
          shiny::tags$td(role = "cell", shiny::selectInput(session$ns(paste0("use_", file$id)),
            shiny::tags$span(class = "sr-only", paste("Section for", file$name)), choices, file$use, selectize = FALSE)),
          shiny::tags$td(role = "cell", shiny::actionButton(session$ns(paste0("remove_", file$id)), "Remove", class = "btn-sm",
            "aria-label" = paste("Remove", file$name)))))))
    })
  })
}
