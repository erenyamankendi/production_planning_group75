# Editable input table. Its text input is the single source of truth for cell edits and spreadsheet pastes.
# row, column: what one row or added column is called on the buttons. Without a column the column names are fixed.
# locked: number of leading columns with fixed names. square: rows and columns list the same names.
# group: tables with the same group share the names in their first column, so one change updates them all.
# named: the first column holds names. fill: value of new cells. allow: text accepted besides numbers,
# separated by spaces, or instead of them with numbers = FALSE. blank: "all" or "diagonal" for cells that may stay empty.
# extra: name of an optional number column in a square table.
facility_table_input <- function(id, label, example_df, help = NULL, row = "row", column = NULL, locked = 1L,
                                 square = FALSE, group = NULL, named = TRUE, fill = "", allow = NULL,
                                 blank = NULL, numbers = TRUE, extra = NULL) {
  example <- utils::capture.output(utils::write.table(example_df, sep = ",", row.names = FALSE,
    quote = TRUE, qmethod = "double", na = ""))
  # A square table grows by adding a name to its rows and its columns together.
  if (square) column <- row
  fixed <- if (is.null(column)) names(example_df) else names(example_df)[seq_len(locked)]
  shiny::tags$section(class = "facility-editor", "data-row" = row, "data-column" = column,
    "data-locked" = paste0("[", paste(encodeString(fixed, quote = "\""), collapse = ","), "]"),
    "data-square" = if (square) "yes", "data-group" = group, "data-named" = if (named) "yes",
    "data-fill" = fill, "data-allow" = allow, "data-blank" = blank,
    "data-numbers" = if (!numbers) "no", "data-extra" = extra,
    shiny::tags$label(class = "facility-editor-title", id = paste0(id, "-title"), "for" = id, label),
    if (!is.null(help)) shiny::tags$p(class = "help-block", help),
    shiny::tags$div(class = "facility-editor-grid", role = "group", "aria-labelledby" = paste0(id, "-title")),
    shiny::tags$div(class = "facility-editor-raw",
      shiny::tags$p(class = "help-block", "Enter comma-separated values with column headers, or paste a table from a spreadsheet. Use a decimal point."),
      shiny::textAreaInput(id, NULL, value = paste(example, collapse = "\n"),
        width = "100%", rows = max(3L, min(9L, nrow(example_df) + 1L)))),
    shiny::tags$div(class = "facility-editor-actions"),
    shiny::tags$p(class = "facility-editor-status", role = "status"))
}

facility_read_table <- function(value, label) {
  fail <- function(reason) stop(paste0(label, ": ", reason), call. = FALSE)
  if (length(value) != 1L || is.na(value) || !nzchar(trimws(value))) fail("enter a table with a header row.")
  value <- sub("^\ufeff", "", value)
  first_line <- strsplit(value, "\n", fixed = TRUE)[[1L]][1L]
  delimiters <- gsub('"([^"]|"")*"', "", first_line)
  separator <- if (grepl("\t", delimiters, fixed = TRUE)) "\t" else ","
  # Check every record. read.table alone can recycle short rows or infer row names.
  input <- textConnection(value)
  on.exit(close(input))
  fields <- utils::count.fields(input, sep = separator, quote = "\"", comment.char = "")
  fields <- fields[!is.na(fields)] # A quoted field may span several physical lines.
  if (length(fields) < 2L) fail("include a header row and at least one data row.")
  if (fields[1L] < 2L || any(fields != fields[1L])) fail("use the same number of columns in every row, including the header.")
  rows <- tryCatch(utils::read.table(text = value, header = FALSE, sep = separator, quote = "\"",
    colClasses = "character", na.strings = NULL, fill = FALSE, comment.char = "",
    check.names = FALSE, stringsAsFactors = FALSE), error = function(e) fail("check the delimiters and quotation marks."))
  headers <- trimws(as.character(unlist(rows[1L, ], use.names = FALSE)))
  if (any(!nzchar(headers)) || anyDuplicated(headers)) fail("give every column a distinct, non-empty name.")
  rows <- rows[-1L, , drop = FALSE]
  names(rows) <- headers
  rownames(rows) <- NULL
  rows[] <- lapply(rows, trimws)
  rows
}

facility_numeric <- function(x, label) {
  values <- suppressWarnings(as.numeric(as.character(x)))
  if (!length(values) || any(!is.finite(values))) {
    stop(paste0(label, ": enter a finite number in every cell. Use a decimal point."), call. = FALSE)
  }
  values
}

facility_columns <- function(table, required, label) {
  headers <- tolower(names(table))
  indices <- match(tolower(required), headers)
  if (anyNA(indices) || anyDuplicated(headers[headers %in% tolower(required)])) {
    stop(paste0(label, ": include each required column once (", paste(required, collapse = ", "), ")."), call. = FALSE)
  }
  result <- table[indices]
  names(result) <- required
  result
}

# blank: "error" asks for a number in every cell, "zero" reads an empty cell as 0,
# "diagonal" does so only from a department to itself.
facility_matrix <- function(table, label, allow_m = FALSE, blank = "error") {
  row_labels <- table[[1L]]
  if (any(!nzchar(row_labels)) || anyDuplicated(row_labels)) {
    stop(paste0(label, ": give every row a distinct, non-empty name in the first column."), call. = FALSE)
  }
  entries <- as.matrix(table[-1L])
  empty <- !nzchar(entries) | entries == "-"
  if (blank == "zero") entries[empty] <- "0"
  if (blank == "diagonal") entries[empty & outer(row_labels, colnames(entries), "==")] <- "0"
  forbidden <- if (allow_m) toupper(entries) == "M" else matrix(FALSE, nrow(entries), ncol(entries))
  entries[forbidden] <- "0"
  values <- matrix(facility_numeric(entries, label), nrow = nrow(entries),
    dimnames = list(row_labels, colnames(entries)))
  values[forbidden] <- Inf
  values
}
