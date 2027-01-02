# "Check or edit data" for the file of a section. The uploaded file itself never changes.
pp_edit_ui <- function(ns, id, scope) pp_more("Check or edit data",
  shiny::div(class = "pp-row-actions",
    shiny::actionButton(ns(paste0(id, "_add")), "Add row", icon = shiny::icon("plus"), class = "btn-sm"),
    shiny::actionButton(ns(paste0(id, "_delete")), "Delete selected", icon = shiny::icon("trash"), class = "btn-sm pp-btn-danger"),
    shiny::actionButton(ns(paste0(id, "_undo")), "Undo all edits", icon = shiny::icon("rotate-left"), class = "btn-sm"),
    pp_help(sprintf("Double-click a cell to edit it. Edits are used in %s only, and the uploaded file does not change.", scope))),
  shiny::div(class = "pp-narrow", DT::DTOutput(ns(paste0(id, "_table")))))

# raw() is the file as it was read (a data frame, NULL or an error) and key() names the file and worksheet,
# so the edits of each file are kept when the user switches between files. Returns the table with the edits.
# typed_numbers = TRUE: a number typed into a text column follows the decimal mark of that column (pp_typed_text).
pp_edit_server <- function(input, output, session, id, raw, key, reset = NULL, typed_numbers = FALSE) {
  edits <- shiny::reactiveVal(list())
  refresh <- shiny::reactiveVal(0L)
  redraw <- function() refresh(shiny::isolate(refresh()) + 1L)
  pp_on_reset(reset, function() { edits(list()); redraw() })
  name <- function(part) paste0(id, "_", part)
  data <- shiny::reactive({
    saved <- edits()[[key()]]
    if (is.null(saved)) raw() else saved
  })
  store <- function(table) {
    original <- raw()
    # Notes of the reader, such as the decimal mark, stay with the edited table.
    for (note in grep("^pp_", names(attributes(original)), value = TRUE)) attr(table, note) <- attr(original, note)
    rownames(table) <- NULL
    current <- edits()
    current[[key()]] <- table
    edits(current)
  }
  output[[name("table")]] <- DT::renderDT({
    # Redrawn for another file and for changed rows; an edited cell is updated in place.
    refresh(); key(); raw()
    table <- shiny::isolate(data())
    shiny::req(is.data.frame(table))
    DT::datatable(table, rownames = FALSE, editable = "cell", selection = "multiple", class = "compact stripe hover",
      callback = pp_edit_callback(session$ns(name("table"))),
      options = list(ordering = FALSE, pageLength = 12L, scrollX = TRUE, dom = if (nrow(table) > 12L) "tp" else "t"))
  }, server = FALSE)
  shiny::observeEvent(input[[name("table_cell_edit")]], {
    edit <- input[[name("table_cell_edit")]]
    table <- data()
    column <- edit$col + 1L
    if (!is.data.frame(table) || edit$row < 1L || edit$row > nrow(table) || column < 1L || column > ncol(table)) return()
    text <- trimws(edit$value)
    old <- table[[column]]
    value <- if (!nzchar(text)) NA else if (is.numeric(old)) suppressWarnings(as.numeric(text)) else if (inherits(old, "Date")) {
      tryCatch(as.Date(text), error = function(e) NA)
    } else if (inherits(old, "POSIXt")) pp_typed_time(text) else if (typed_numbers && !pp_code_column(names(table)[column])) {
      pp_typed_text(old, edit$row, text)
    } else text
    if (nzchar(text) && is.na(value)) {
      shiny::showNotification("This column needs another kind of value. The edit was not applied.", type = "error")
      pp_show_cell(session, name("table"), edit, old[edit$row])
      return()
    }
    table[[column]][edit$row] <- value
    store(table)
    pp_show_cell(session, name("table"), edit, table[[column]][edit$row])
  })
  shiny::observeEvent(input[[name("add")]], {
    table <- data()
    if (!is.data.frame(table)) return()
    store(table[c(seq_len(nrow(table)), NA_integer_), , drop = FALSE])
    redraw()
  })
  shiny::observeEvent(input[[name("delete")]], {
    table <- data()
    rows <- input[[name("table_rows_selected")]]
    if (!length(rows)) return(shiny::showNotification("Click the rows to delete first.", type = "message"))
    if (length(rows) >= nrow(table)) return(shiny::showNotification("At least one row must stay.", type = "warning"))
    store(table[-rows, , drop = FALSE])
    redraw()
  })
  shiny::observeEvent(input[[name("undo")]], {
    current <- edits()
    current[[key()]] <- NULL
    edits(current)
    redraw()
  })
  data
}
