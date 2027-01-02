pp_excel_column_letter <- function(index) {
  vapply(index, function(k) {
    letters <- character()
    while (k > 0) { remainder <- (k - 1L) %% 26L; letters <- c(LETTERS[remainder + 1L], letters); k <- (k - 1L) %/% 26L }
    paste(letters, collapse = "")
  }, character(1))
}

# Cell kinds for a list-typed sheet: "empty", "text", "number", "date" or "other".
pp_cell_kinds <- function(raw) {
  kinds <- vapply(raw, function(column) vapply(column, function(cell) {
    if (is.null(cell) || length(cell) != 1L || is.na(cell)) "empty"
    else if (inherits(cell, c("Date", "POSIXt"))) "date"
    else if (is.numeric(cell)) "number"
    else if (is.character(cell)) if (nzchar(trimws(cell))) "text" else "empty"
    else "other"
  }, character(1)), character(nrow(raw)))
  matrix(kinds, nrow = nrow(raw))
}

# The text of every cell, "" for empty cells. Used with the kinds to tell column names from values.
pp_cell_texts <- function(raw) {
  texts <- vapply(raw, function(column) vapply(column, function(cell) {
    if (is.null(cell) || length(cell) != 1L || is.na(cell)) "" else trimws(as.character(cell))
  }, character(1)), character(nrow(raw)))
  matrix(texts, nrow = nrow(raw))
}

pp_missing_marks <- c("n/a", "na", "nan", "-", "--", "?", "#n/a", "yok")

# Text that stands for a value: a number, a date or a mark for a missing value. Column names are not like this.
pp_value_text <- function(text) {
  text <- trimws(text)
  grepl("^[+-]?[0-9]+([.,][0-9]+)*$", text) | grepl("^[0-9]{1,4}[-./][0-9]{1,2}([-./][0-9]{1,4})?$", text) |
    tolower(text) %in% pp_missing_marks
}

# Column names used by the sections, compared as whole names.
pp_known_header <- function(labels) {
  ap_header_key(sub(ap_unit_suffix_pattern, "", labels, perl = TRUE)) %in% c(ap_header_key(pp_period_names),
    "periodname", "monthname", "donemadi", "demand", "demandforecast", "forecast", "sales", "talep", "taleptahmini", "tahmin", "satis",
    ap_days_headers, ap_hours_headers, "item", "itemcode", "itemname", "code", "sku", "product", "productcode", "name", "kod",
    "urun", "urunkodu", "malzeme", "unitcost", "cost", "price", "unitprice", "maliyet", "birimmaliyet", "fiyat", "birimfiyat",
    "orderingcost", "ordercost", "setupcost", "holdingcost", "productionrate", "leadtime", "probability", "frequency", "count",
    "olasilik", "frekans", "department", "machine", "job", "site", "factor", "weight", "x", "y", "load", "area")
}

# Names of single periods, in English and Turkish: Jan, Ocak 2026, Monday, Q1, 2026 Q1, Week 1, W05, 3. hafta, Period 2.
pp_period_value <- function(text) {
  months <- paste("jan(uary)?", "feb(ruary)?", "mar(ch)?", "apr(il)?", "may", "june?", "july?", "aug(ust)?", "sept?(ember)?", "oct(ober)?",
    "nov(ember)?", "dec(ember)?", "ocak?", "sub(at)?", "mart", "nis(an)?", "mayis", "haz(iran)?", "tem(muz)?", "agu(stos)?",
    "eylul", "eyl", "ekim?", "kas(im)?", "ara(lik)?", sep = "|")
  days <- paste("mon(day)?", "tue(sday)?", "wed(nesday)?", "thu(rsday)?", "fri(day)?", "sat(urday)?", "sun(day)?", "pazartesi", "pzt",
    "sali?", "carsamba", "car", "persembe", "per", "cuma", "cum", "cumartesi", "cmt", "pazar", "paz", sep = "|")
  word <- "quarter|week|period|day|month|year|hour|ceyrek|hafta|donem|gun|ay|yil|saat"
  grepl(sprintf("^((%s)[0-9]{0,4}|[0-9]{2,4}(%s)|%s|([0-9]{2,4})?[qc][1-4]|[qc][1-4][0-9]{2,4}|([0-9]{4})?(w|wk|h)[0-9]{1,2}|(%s)[0-9]+|[0-9]+(%s))$",
    months, months, days, word, word), ap_header_key(text))
}

# The shape of a label: digits become 9 and a single letter becomes A, so P1 and P2 or X and Y look alike.
pp_label_form <- function(text) ifelse(grepl("^[[:alpha:]]$", text), "A", gsub("[0-9]+", "9", text))

# What the first row of a table is, from its own cells and the rows below it (matrices of kinds and texts).
# names: TRUE for column names, FALSE for a record. sure: FALSE when the row can be read both ways; it is then shown
# to the user, who can switch it. A record is never used as column names without a notice.
pp_first_row_role <- function(kinds, texts, below_kinds, below_texts) {
  role <- function(names, sure) list(names = names, sure = sure)
  used <- kinds != "empty"
  if (!any(used)) return(role(TRUE, TRUE))
  value <- kinds == "number" | kinds == "date" | (kinds == "text" & pp_value_text(texts))
  if (!any(value)) return(role(TRUE, TRUE)) # Period | Demand
  # An empty corner above a filled first column belongs to the names of a matrix.
  start <- which(used | colSums(below_kinds != "empty") > 0L)[1L]
  if (!used[start]) return(role(TRUE, all(texts[value] %in% below_texts[, start])))
  if (all(value[used])) return(role(FALSE, TRUE)) # 1 | 10
  names <- texts[used & !value]
  first <- which(used)[1L]
  below <- below_texts[, first]
  below <- below[nzchar(below)]
  # A matrix repeats its column names in the first column: Department | 1 | 2 above the rows 1 and 2.
  if (sum(value) > 1L && all(texts[value] %in% below)) return(role(TRUE, TRUE))
  numbers <- suppressWarnings(as.numeric(texts[value]))
  years <- !anyNA(numbers) && all(numbers %in% 1900:2100)
  series <- length(numbers) > 1L && !anyNA(numbers) && (years || all(diff(numbers) == 1)) # Line | 2024 | 2025
  # X, Y and T are also names of records, so one letter alone does not make a header.
  known <- any(pp_known_header(names) & nchar(names) > 1L) || any(pp_code_column(names) & !grepl("[ 0-9]", names))
  if (known) return(role(TRUE, series))
  if (!value[first]) {
    form <- pp_label_form(texts[first])
    alike <- grepl("^A$|9", form) && mean(pp_label_form(below) == form) > 0.5
    if (pp_period_value(texts[first]) || (length(below) && alike)) return(role(FALSE, TRUE)) # Jan | 2000, P1 | 2000
  }
  if (series && !(years && sum(below_kinds[, value] != "empty") > 0L &&
      all(suppressWarnings(as.numeric(below_texts[, value][below_kinds[, value] != "empty"])) %in% 1900:2100))) return(role(TRUE, FALSE))
  role(FALSE, FALSE)
}

# The header is an all-text row with at least two labels. A text row inside a table can look the same, so a row
# under an earlier header counts as data when its cells are values typed as text (3 | 30), when the earlier row
# holds known column names and this one does not, or when the columns hold numbers above it as they do below it.
# Of the remaining rows, the one with the most values beneath its labels up to the next such row is the header.
# Without one, the first non-empty row is used. A sheet with one cell in every row has its own rule.
pp_detect_header_row <- function(kinds, texts) {
  filled <- which(rowSums(kinds != "empty") > 0L)
  if (!length(filled)) return(NA_integer_)
  if (all(rowSums(kinds != "empty") <= 1L)) return(pp_one_column_header(kinds, texts, filled))
  candidates <- which(rowSums(kinds == "text") >= 2L & rowSums(kinds == "number" | kinds == "date") == 0L)
  if (!length(candidates)) return(filled[1])
  value <- kinds == "number" | kinds == "date"
  known <- vapply(candidates, function(row) sum(pp_known_header(texts[row, kinds[row, ] == "text"])), numeric(1))
  headers <- 1L
  for (i in seq_along(candidates)[-1L]) {
    top <- candidates[tail(headers, 1L)]; row <- candidates[i]
    columns <- kinds[row, ] == "text"
    above <- if (row - top > 1L) value[(top + 1L):(row - 1L), , drop = FALSE]
    attached <- all((top:row) %in% filled) && all(kinds[top, columns] == "text")
    last <- if (i < length(candidates)) candidates[i + 1L] - 1L else nrow(kinds)
    below <- if (last > row) columns & colSums(value[(row + 1L):last, , drop = FALSE]) > 0L else columns & FALSE
    inside <- attached && known[i] <= known[tail(headers, 1L)] && (
      all(pp_value_text(texts[row, columns])) ||
      (known[tail(headers, 1L)] >= 2L && known[i] == 0L) ||
      (!is.null(above) && any(below) && all(colMeans(above[, below, drop = FALSE]) >= 0.5)))
    if (!inside) headers <- c(headers, i)
  }
  candidates <- candidates[headers]
  counted <- value | (kinds == "text" & pp_value_text(texts))
  scores <- vapply(seq_along(candidates), function(i) {
    row <- candidates[i]
    last <- if (i < length(candidates)) candidates[i + 1L] - 1L else nrow(kinds)
    if (last <= row) 0 else sum(counted[(row + 1L):last, kinds[row, ] == "text"])
  }, numeric(1))
  if (max(scores) > 0) return(candidates[which.max(scores)])
  # Only numbers above and nothing below: the text row is a note under a table without a header.
  if (filled[1] < candidates[1] && any(value[filled[1], ])) filled[1] else candidates[1]
}

# The header of a sheet with one cell in every row (Talep raporu, Demand, 16, 17, 20). It is a known column name with
# most of the values below it, or else the last name above the first value. Another text between two values is a
# wrong cell, and a list of numbers alone has no header.
pp_one_column_header <- function(kinds, texts, filled) {
  counted <- kinds == "number" | kinds == "date" | (kinds == "text" & pp_value_text(texts))
  if (!any(counted)) return(filled[1L])
  column <- which.max(colSums(counted))
  values <- which(counted[, column])
  names <- which(kinds[, column] == "text" & !counted[, column])
  known <- names[pp_known_header(texts[names, column])]
  known <- known[vapply(known, function(row) sum(values > row) > sum(values < row), logical(1))]
  if (length(known)) return(tail(known, 1L))
  names <- names[names < values[1L]]
  if (length(names)) tail(names, 1L) else filled[1L]
}

# Columns that name things. Their values stay as they are written, so a code such as 007 keeps its zeros.
pp_code_column <- function(name) {
  key <- ap_header_key(name)
  grepl("item|code|sku|part|product(?!ion)|name|department|machine|site|factor|kod|urun|malzeme|bolum|makine", key, perl = TRUE) &
    !grepl("cost|price|demand|rate|maliyet|fiyat|talep", key)
}

# A number typed as text, without leading zeros (30, 10.5, 10,5), and the ones that can mean 1.5 or 1500.
pp_plain_number <- "^[+-]?(0|[1-9][0-9]*)([.,][0-9]+)?$"
pp_unclear_number <- "^[+-]?[1-9][0-9]{0,2}[.,][0-9]{3}$"

# The decimal mark that the numbers typed as text in one column use: "," or ".", or "" when they do not tell it
# (only 1.500) or contradict each other (10,5 and 13.5). Whole numbers alone give ".".
pp_number_mark <- function(values) {
  values <- trimws(values[!is.na(values)])
  marked <- values[grepl(pp_plain_number, values) & grepl("[.,]", values)]
  if (!length(marked)) return(".")
  comma <- grepl(",", marked, fixed = TRUE)
  if (all(grepl(pp_unclear_number, marked)) || (any(comma) && !all(comma))) "" else if (all(comma)) "," else "."
}

# Numbers that Excel stores as text ("30"). Only a column where every filled cell is a plain number is changed.
# 1.500 can mean 1.5 or 1500, so a column with such cells and no clearer one stays text. The same with a comma.
# numbers: the cells that Excel already stores as numbers, NA for the others. They say nothing about the mark of the
# texts and are used as they are, so 12.5 next to the text 10,5 stays 12.5.
pp_text_numbers <- function(x, numbers = NULL) {
  if (!is.character(x)) return(x)
  real <- if (is.null(numbers)) rep(FALSE, length(x)) else !is.na(numbers)
  values <- trimws(x[!is.na(x) & !real])
  if (!length(values) || !all(grepl(pp_plain_number, values))) return(x)
  mark <- pp_number_mark(values)
  if (!nzchar(mark)) return(x)
  out <- suppressWarnings(as.numeric(if (mark == ",") sub(",", ".", x, fixed = TRUE) else x))
  out[real] <- numbers[real]
  if (mark == ",") structure(out, comma = TRUE) else out
}

# The real numbers of a column of cells, NA for every other cell.
pp_cell_numbers <- function(cells) vapply(cells, function(cell) {
  if (is.numeric(cell) && length(cell) == 1L && !inherits(cell, c("Date", "POSIXt")) && is.finite(cell)) as.numeric(cell) else NA_real_
}, numeric(1))

# A cell typed by the user into a column of texts. The user types numbers with a decimal point, so 11.5 follows the
# mark of its column and a typed 1.234 is written so that it stays clear.
pp_typed_text <- function(x, row, text) {
  text <- trimws(text)
  if (!grepl("^[+-]?(0|[1-9][0-9]*)([.][0-9]+)?$", text)) return(text)
  if (grepl(pp_unclear_number, text)) text <- paste0(text, "0")
  if (pp_number_mark(x[-row]) == ",") sub(".", ",", text, fixed = TRUE) else text
}
# The column after an edit: numbers once every cell is clear. `unclear` says that the file did not tell its decimal
# mark, so a number typed later does not decide for the cells of the file.
pp_edited_column <- function(x, name, unclear = FALSE) {
  if (!is.character(x) || pp_code_column(name) || (unclear && any(grepl(pp_unclear_number, trimws(x[!is.na(x)]))))) return(x)
  out <- pp_text_numbers(x)
  attr(out, "comma") <- NULL
  out
}

pp_simplify_cells <- function(cells) {
  present <- !vapply(cells, function(cell) is.null(cell) || length(cell) != 1L || is.na(cell) ||
                                     (is.character(cell) && !nzchar(trimws(cell))), logical(1))
  values <- cells[present]
  if (!length(values)) return(rep(NA_real_, length(cells)))
  if (all(vapply(values, function(x) is.numeric(x) && !inherits(x, c("Date", "POSIXt")), logical(1)))) {
    out <- rep(NA_real_, length(cells)); out[present] <- unlist(values); return(out)
  }
  if (all(vapply(values, inherits, logical(1), "POSIXt"))) {
    out <- as.POSIXct(rep(NA_real_, length(cells)), origin = "1970-01-01", tz = "UTC")
    out[present] <- as.POSIXct(vapply(values, as.numeric, numeric(1)), origin = "1970-01-01", tz = "UTC")
    return(out)
  }
  # Dates beside other cells become text. When one of them has a time, all keep it, so 21:00 is not reduced to its day.
  times <- vapply(values, function(x) if (inherits(x, "POSIXt")) round(as.numeric(x)) else NA_real_, numeric(1))
  form <- if (any(times %% 86400 != 0, na.rm = TRUE)) if (any(times %% 60 != 0, na.rm = TRUE)) "%Y-%m-%d %H:%M:%S" else "%Y-%m-%d %H:%M" else "%Y-%m-%d"
  out <- rep(NA_character_, length(cells))
  out[present] <- vapply(seq_along(values), function(i) {
    x <- values[[i]]
    if (!is.na(times[i])) format(as.POSIXct(times[i], origin = "1970-01-01", tz = "UTC"), form, tz = "UTC")
    else if (is.numeric(x)) format(x, digits = 15) else trimws(as.character(x))
  }, character(1))
  out
}

# first_row: "auto", or the user's choice "names" or "data" for a first row that can be read both ways.
pp_read_excel_table <- function(path, sheet, text_numbers = FALSE, keep_summary = FALSE, first_row = "auto") {
  # The reader's own message names a temporary file on the server, so a damaged file gets a plain one.
  if (inherits(tryCatch(readxl::excel_sheets(path), error = identity), "error")) {
    pp_stop("This Excel file could not be opened. Open it in Excel, save it again as .xlsx and upload it.")
  }
  raw <- readxl::read_excel(path, sheet = sheet, col_names = FALSE, col_types = "list",
                            range = readxl::cell_limits(c(1L, 1L), c(NA_integer_, NA_integer_)),
                            .name_repair = "minimal")
  pp_table_from_cells(raw, text_numbers, keep_summary, first_row)
}

# Names of rows that add up or average the rows above them. A year may follow after a space (Total 2026). Any other
# number belongs to a code, so an item named SUM-123 stays an item.
pp_summary_label <- function(text) {
  text <- sub("[[:space:]]+[-(/]?[[:space:]]*(19|20)[0-9]{2}[):]*[[:space:]]*$", "", text)
  grepl(paste0("^(the)?(grand|sub|overall|yearly|annual|genel|ara|yillik)?(total|totals|toplam|toplami|sum|average|mean|ortalama)",
    "(demand|sales|talep|satis)?$|^(toplam|genel)(talep|satis|toplam)$"), ap_header_key(text))
}

# The rows at the end of a table that summarize it (Total | 360). labels: the first filled cell of every row.
# At least one row stays in the table.
pp_summary_rows <- function(labels) {
  rows <- integer(); last <- length(labels)
  while (last > 1L && (!nzchar(labels[last]) || pp_summary_label(labels[last]))) {
    if (nzchar(labels[last])) rows <- c(last, rows)
    last <- last - 1L
  }
  rows
}

# Rows below the last complete row that look like records with missing values: a mark such as n/a stands for a
# value, or the first column continues as above (9 after 1 to 8, C after A and B). Totals and notes do not count.
pp_unfinished_rows <- function(kinds, texts, last) {
  above <- kinds[seq_len(last), , drop = FALSE]
  key <- which(colSums(above != "empty") > 0L)[1L]
  keys <- texts[seq_len(last), key]
  keys <- keys[nzchar(keys)]
  words <- function(text) lengths(strsplit(text, "[[:space:]]+"))
  rows <- (last + 1L):nrow(kinds)
  rows[vapply(rows, function(row) {
    cells <- texts[row, ]
    filled <- cells[nzchar(cells)]
    if (!length(filled) || pp_summary_label(filled[1L])) return(FALSE)
    if (any(tolower(cells[-key]) %in% pp_missing_marks)) return(TRUE)
    text <- cells[key]
    if (!nzchar(text) || grepl(":", text, fixed = TRUE) || grepl("^(note|not$|source|kaynak|checked|prepared|aciklama|comment|remark)", ap_header_key(text))) return(FALSE)
    if (any(above[, key] == "number" | above[, key] == "date")) pp_value_text(text)
    else nchar(text) <= 1.5 * max(nchar(keys)) && words(text) <= max(words(keys))
  }, logical(1))]
}

pp_row_text <- function(cells) paste(cells[!is.na(cells) & nzchar(cells)], collapse = " | ")
# Rows that were found but not imported, shown to the user by pp_left_out_server().
pp_left_out <- function(rows, texts, kind) data.frame(row = as.integer(rows), text = as.character(texts), kind = rep(kind, length(rows)), stringsAsFactors = FALSE)

# The first row with its role, for the reader and for the notice. choice is "auto", "names" or "data".
pp_first_row <- function(kinds, texts, below_kinds, below_texts, row, choice = "auto") {
  role <- pp_first_row_role(kinds, texts, below_kinds, below_texts)
  # The row can serve as column names when its names are complete and differ.
  cells <- texts[kinds != "empty"]
  usable <- length(cells) > 0L && !anyDuplicated(cells) && nrow(below_kinds) > 0L && any(below_kinds != "empty")
  if (choice == "data") role$names <- FALSE
  if (choice == "names" && usable) role$names <- TRUE
  c(role, list(row = row, text = pp_row_text(texts), usable = usable, chosen = choice != "auto"))
}

# Table from the cells of a worksheet (a list of columns, each a list of cells).
# text_numbers = TRUE also reads numbers stored as text, except in columns of codes and names.
# keep_summary = TRUE keeps a total row at the end as data. first_row is explained at pp_read_excel_table().
pp_table_from_cells <- function(raw, text_numbers = FALSE, keep_summary = FALSE, first_row = "auto") {
  if (!nrow(raw) || !ncol(raw)) pp_stop("The worksheet is empty.")
  kinds <- pp_cell_kinds(raw)
  texts <- pp_cell_texts(raw)
  header <- pp_detect_header_row(kinds, texts)
  if (is.na(header)) pp_stop("The worksheet is empty.")
  first <- pp_first_row(kinds[header, ], texts[header, ], kinds[-seq_len(header), , drop = FALSE], texts[-seq_len(header), , drop = FALSE],
    header, first_row)
  no_header <- !first$names
  body_rows <- if (no_header) header:nrow(raw) else if (header < nrow(raw)) (header + 1L):nrow(raw) else integer()
  labels <- vapply(raw[header, ], function(cell) {
    cell <- cell[[1]]
    if (is.null(cell) || length(cell) != 1L || is.na(cell)) "" else trimws(as.character(cell))
  }, character(1))
  if (no_header) labels[] <- ""
  has_values <- if (length(body_rows)) colSums(kinds[body_rows, , drop = FALSE] != "empty") > 0L else rep(FALSE, ncol(raw))
  keep <- nzchar(labels) | has_values
  if (!any(keep)) pp_stop("The worksheet has no columns with a header or values.")
  letters <- pp_excel_column_letter(which(keep))
  labels <- labels[keep]
  labels[!nzchar(labels)] <- paste("Column", letters[!nzchar(labels)])
  repeated <- labels %in% labels[duplicated(labels)]
  labels[repeated] <- paste0(labels[repeated], " (", letters[repeated], ")")
  note_rows <- integer()
  if (length(body_rows)) {
    body <- kinds[body_rows, keep, drop = FALSE]
    filled <- which(rowSums(body != "empty") > 0L)
    body_rows <- if (length(filled)) body_rows[seq_len(max(filled))] else integer()
    body <- body[seq_along(body_rows), , drop = FALSE]
    # Notes below the table ("Source: ...", "Checked by ..."): the rows after the last row with a number, date or
    # logical value, when each fills at most half of the columns in use and the block is set apart by an empty row
    # or puts text into a column that holds only numbers or dates above. They are reported, not imported.
    # Rows that look like a record with missing values stay as data, so the user is asked for the values.
    valued <- which(rowSums(body == "number" | body == "date" | body == "other") > 0L)
    if (length(valued) && max(valued) < length(body_rows)) {
      last <- max(valued)
      unfinished <- pp_unfinished_rows(body, texts[body_rows, keep, drop = FALSE], last)
      if (length(unfinished)) {
        # Empty rows between the table and the record are not records themselves.
        rows <- seq_along(body_rows)
        rows <- rows[rows <= last | rows > max(unfinished) | rowSums(body != "empty") > 0L]
        last <- match(max(unfinished), rows)
        body_rows <- body_rows[rows]
        body <- body[rows, , drop = FALSE]
      }
      # A total without a stored value ends the table, it is not part of the notes.
      first_text <- function(row) c(Filter(nzchar, texts[body_rows[row], keep]), "")[1L]
      while (last < length(body_rows) && pp_summary_label(first_text(last + 1L))) last <- last + 1L
      if (last < length(body_rows)) {
        trailing <- body[(last + 1L):length(body_rows), , drop = FALSE]
        above <- body[seq_len(last), , drop = FALSE]
        typed <- colSums(above == "number" | above == "date" | above == "other") > 0L & colSums(above == "text") == 0L
        # Columns without any value do not count, so an empty Note column changes nothing.
        sparse <- all(rowSums(trailing != "empty") <= max(1L, sum(colSums(above != "empty") > 0L) %/% 2L))
        separated <- all(trailing[1L, ] == "empty")
        if (sparse && (separated || any(trailing[, typed, drop = FALSE] == "text"))) {
          note_rows <- body_rows[(last + 1L):length(body_rows)][rowSums(trailing != "empty") > 0L]
          body_rows <- body_rows[seq_len(last)]
        }
      }
    }
  }
  # A total row at the end would count as one more period or item, so it is left out unless the user keeps it.
  summary_rows <- body_rows[pp_summary_rows(vapply(body_rows, function(row) {
    cells <- texts[row, keep]
    c(cells[nzchar(cells)], "")[1L]
  }, character(1)))]
  if (length(summary_rows) && !keep_summary) {
    body_rows <- body_rows[body_rows < summary_rows[1L]]
    body_rows <- body_rows[seq_len(max(which(rowSums(kinds[body_rows, keep, drop = FALSE] != "empty") > 0L)))]
  }
  row_texts <- function(rows) vapply(rows, function(row) pp_row_text(texts[row, keep]), character(1))
  data <- lapply(which(keep), function(j) pp_simplify_cells(raw[[j]][body_rows]))
  data <- as.data.frame(stats::setNames(data, labels), check.names = FALSE, stringsAsFactors = FALSE)
  if (text_numbers) {
    was_text <- vapply(data, is.character, logical(1))
    unclear <- character()
    for (j in which(was_text & !pp_code_column(labels))) {
      numbers <- pp_cell_numbers(raw[[which(keep)[j]]][body_rows])
      texts_only <- data[[j]][is.na(numbers)]
      data[[j]] <- pp_text_numbers(data[[j]], numbers)
      if (isTRUE(attr(data[[j]], "comma"))) { attr(data[[j]], "comma") <- NULL; attr(data, "pp_decimal") <- "," }
      if (!is.character(data[[j]])) next
      # Still text because of a wrong cell. The real numbers follow the mark of the texts, so the column becomes
      # numbers once the cell is corrected.
      mark <- pp_number_mark(texts_only)
      if (mark == ",") data[[j]][!is.na(numbers)] <- sub(".", ",", data[[j]][!is.na(numbers)], fixed = TRUE)
      filled <- texts_only[!is.na(texts_only)]
      if (mark == "" && mean(grepl(pp_plain_number, trimws(filled))) > 0.5) unclear <- c(unclear, names(data)[j])
    }
    attr(data, "pp_text_numbers") <- names(data)[was_text & vapply(data, is.numeric, logical(1))]
    attr(data, "pp_unclear") <- unclear
  }
  # Rows with numbers above the header are not read, so the user is told about them.
  attr(data, "pp_skipped_rows") <- which(rowSums(kinds[seq_len(header - 1L), , drop = FALSE] == "number") > 0L)
  attr(data, "pp_header_row") <- if (!no_header) header
  attr(data, "pp_no_header") <- no_header
  attr(data, "pp_first_row") <- first
  # Text above the column names, such as the title of a report.
  titles <- which(rowSums(kinds[seq_len(header - 1L), , drop = FALSE] != "empty") > 0L)
  titles <- setdiff(titles, attr(data, "pp_skipped_rows"))
  attr(data, "pp_titles") <- pp_left_out(titles, vapply(titles, function(row) pp_row_text(texts[row, ]), character(1)), "title")
  # Where each value stands in the worksheet, so a message can name the cell.
  attr(data, "pp_rows") <- body_rows
  attr(data, "pp_letters") <- stats::setNames(letters, names(data))
  attr(data, "pp_note_rows") <- note_rows
  attr(data, "pp_left_out") <- rbind(pp_left_out(summary_rows, row_texts(summary_rows), "summary"),
                                     pp_left_out(note_rows, row_texts(note_rows), "note"))
  attr(data, "pp_summary_kept") <- keep_summary
  data
}

# CSV text as UTF-8 lines, independent of the session locale. Lines that are not valid UTF-8 are
# read as Windows-1254, the encoding of "CSV (Comma delimited)" files saved by Turkish Excel.
pp_csv_lines <- function(path) {
  bytes <- readBin(path, "raw", n = 4L)
  if (length(bytes) >= 2L && ((bytes[1] == 0xff && bytes[2] == 0xfe) || (bytes[1] == 0xfe && bytes[2] == 0xff))) {
    pp_stop("This file is UTF-16 text. Save it in Excel as 'CSV UTF-8 (Comma delimited)' or upload the Excel workbook.")
  }
  lines <- readLines(path, warn = FALSE, skipNul = TRUE)
  if (!length(lines)) pp_stop("The CSV file is empty.")
  first <- charToRaw(lines[1])
  if (length(first) >= 3L && identical(first[1:3], as.raw(c(0xef, 0xbb, 0xbf)))) lines[1] <- rawToChar(first[-(1:3)])
  valid <- validUTF8(lines)
  if (!all(valid)) {
    converted <- iconv(lines[!valid], "CP1254", "UTF-8")
    failed <- is.na(converted)
    if (any(failed)) converted[failed] <- iconv(lines[!valid][failed], "latin1", "UTF-8")
    lines[!valid] <- converted
  }
  Encoding(lines) <- "UTF-8"
  lines
}

# read.table on the decoded lines, with every cell as text: pp_csv_types() finds the number columns afterwards.
# A parser warning or error means rows were merged or dropped, so the import stops.
pp_read_csv_table <- function(lines, separator, ..., first_row = "auto", header = TRUE) {
  problem <- function(condition) pp_stop(sprintf(
    "The CSV file could not be read completely (%s). Check for an unclosed quotation mark or rows with a different number of columns.",
    conditionMessage(condition)))
  data <- tryCatch(utils::read.table(text = lines, header = header, sep = separator, quote = '"', comment.char = "",
                             check.names = FALSE, stringsAsFactors = FALSE, colClasses = "character", ...),
           warning = problem, error = problem)
  if (!header) {
    names(data) <- paste("Column", pp_excel_column_letter(seq_along(data)))
    attr(data, "pp_no_header") <- TRUE
    return(data)
  }
  labels <- trimws(names(data))
  labels[is.na(labels)] <- ""
  cells <- matrix(trimws(unlist(data, use.names = FALSE)), nrow = nrow(data), ncol = ncol(data))
  cells[is.na(cells)] <- ""
  kind <- function(text) ifelse(nzchar(text), "text", "empty")
  first <- pp_first_row(kind(labels), labels, structure(kind(cells), dim = dim(cells)), cells, 1L, first_row)
  if (!first$names) data <- pp_read_csv_table(lines, separator, ..., header = FALSE)
  attr(data, "pp_first_row") <- first
  data
}

# The columns of a CSV read as text, with numbers where the whole column holds numbers. A CSV has no cell types, so
# the text decides: 007 and 12345678901234567 would change as numbers, and so would 1.10 or T in a column of codes.
# Such columns stay text. A column of measures (Demand 010) is always read as numbers.
# first_is_code = TRUE: the first column names things whatever it is called, as in the tables of the facility sections.
pp_csv_types <- function(data, mark = ".", first_is_code = FALSE) {
  measure <- grepl("demand|talep|cost|maliyet|price|fiyat|rate|quantity|qty|miktar|sales|satis|forecast|tahmin|hour|saat|days|gun|load|weight|area|volume|stock|stok|labour|labor|rent|distance|frequency|probability",
    ap_header_key(names(data)))
  # Item A can also be a series, so only names that are codes for certain keep forms such as 1.10.
  code <- grepl("(code|kod|kodu|sku|id|no)$", ap_header_key(names(data))) | (first_is_code & seq_along(data) == 1L) |
    ap_header_key(names(data)) %in% c(inv_header_names$code, "department", "machine", "site", "factor", "job", "bolum", "makine")
  zeros <- character()
  for (j in seq_along(data)) {
    text <- trimws(data[[j]])
    filled <- text[!is.na(text) & nzchar(text)]
    typed <- utils::type.convert(data[[j]], as.is = TRUE, dec = mark, na.strings = character())
    if (length(filled) && !is.character(typed)) {
      padded <- any(grepl("^[+-]?0[0-9]", filled))
      kept <- if (code[j]) !identical(as.character(typed)[!is.na(typed)], filled) else
        !measure[j] && (padded || any(grepl("^[+-]?[0-9]{16,}$", filled)))
      if (kept) { if (padded) zeros <- c(zeros, names(data)[j]); next }
    }
    data[[j]] <- typed
  }
  attr(data, "pp_zero_codes") <- zeros
  data
}

# Leaves a total row at the end of a CSV table out. The columns still hold text here.
pp_csv_summary <- function(data, keep_summary = FALSE) {
  no_header <- isTRUE(attr(data, "pp_no_header"))
  cells <- as.matrix(as.data.frame(lapply(data, function(x) trimws(as.character(x))), stringsAsFactors = FALSE))
  cells[is.na(cells)] <- ""
  rows <- pp_summary_rows(apply(cells, 1L, function(row) c(row[nzchar(row)], "")[1L]))
  left <- pp_left_out(rows + !no_header, apply(cells[rows, , drop = FALSE], 1L, pp_row_text), "summary")
  first <- attr(data, "pp_first_row")
  if (length(rows) && !keep_summary) data <- data[seq_len(rows[1L] - 1L), , drop = FALSE]
  attr(data, "pp_first_row") <- first
  attr(data, "pp_left_out") <- left
  attr(data, "pp_no_header") <- no_header
  attr(data, "pp_summary_kept") <- keep_summary
  data
}

# Shows the rows of a file that were not imported and lets the user keep a total row as data. key() names the
# file and worksheet, data() is the table as it was read. Returns TRUE while the total row is kept. The attribute
# "first_row" gives the user's choice for a first row that can be read both ways, for the first_row argument of the readers.
pp_left_out_server <- function(input, output, session, key, data, id = "left_out") {
  kept <- shiny::reactiveVal(character())
  roles <- shiny::reactiveVal(list())
  button <- paste0(id, "_summary")
  switch_row <- paste0(id, "_first_row")
  output[[id]] <- shiny::renderUI({
    table <- tryCatch(data(), error = function(e) NULL)
    left <- attr(table, "pp_left_out")
    no_header <- isTRUE(attr(table, "pp_no_header"))
    first <- attr(table, "pp_first_row")
    titles <- attr(table, "pp_titles")
    doubtful <- !no_header && length(first) && (!first$sure || first$chosen)
    if (!no_header && !doubtful && (is.null(left) || !nrow(left)) && (is.null(titles) || !nrow(titles))) return(NULL)
    describe <- function(rows) paste(sprintf("row %d (%s)", rows$row, rows$text), collapse = ", ")
    summary <- left[left$kind == "summary", , drop = FALSE]
    notes <- left[left$kind == "note", , drop = FALSE]
    shiny::tagList(
      if (no_header) shiny::div(class = "alert alert-warning", paste("The first row holds values, so this table has no column names. Every row is read as data and the",
        "columns are called Column A, Column B. Choose the columns to use, or add a header row such as Period | Demand to the file."),
        if (isTRUE(first$usable)) shiny::actionButton(session$ns(switch_row), sprintf("Use row %d as column names", first$row), class = "btn-sm")),
      if (doubtful) shiny::div(class = "alert alert-warning", sprintf("Row %d gives the column names: %s. ", first$row, first$text),
        shiny::actionButton(session$ns(switch_row), "Read it as data", class = "btn-sm")),
      if (length(titles) && nrow(titles)) shiny::p(class = "help-block", sprintf("Not imported, because it stands above the column names: %s.", describe(titles))),
      if (length(summary) && nrow(summary)) {
        used <- isTRUE(attr(table, "pp_summary_kept"))
        shiny::div(class = "alert alert-warning", sprintf(if (used) "A total is used as data: %s. " else "Not imported, because it looks like a total: %s. ", describe(summary)),
          shiny::actionButton(session$ns(button), if (used) "Leave it out" else "Use it as data", class = "btn-sm"))
      },
      if (length(notes) && nrow(notes)) shiny::p(class = "help-block", sprintf("Not imported, because it looks like a note: %s.", describe(notes))))
  })
  shiny::observeEvent(input[[button]], {
    current <- kept()
    kept(if (key() %in% current) setdiff(current, key()) else c(current, key()))
  })
  shiny::observeEvent(input[[switch_row]], {
    first <- attr(tryCatch(data(), error = function(e) NULL), "pp_first_row")
    if (!length(first)) return()
    current <- roles()
    current[[key()]] <- if (first$names) "data" else "names"
    roles(current)
  })
  structure(shiny::reactive(key() %in% kept()), first_row = shiny::reactive(roles()[[key()]] %||% "auto"))
}

# A text column whose values are all numbers and at least one is written with a decimal comma (10,5).
pp_comma_numbers <- function(x) {
  values <- if (is.character(x)) trimws(x[!is.na(x)]) else character()
  length(values) > 0L && all(grepl("^[+-]?[0-9]+(,[0-9]+)?$", values)) && any(grepl(",", values, fixed = TRUE))
}

pp_read_dataset <- function(path, filename, sheet = NULL, separator = "auto", decimal = "auto", text_numbers = TRUE, keep_summary = FALSE,
                            first_row = "auto", first_is_code = FALSE) {
  extension <- tolower(tools::file_ext(filename))
  if (extension == "xlsx") {
    if (!requireNamespace("readxl", quietly = TRUE)) pp_stop("The readxl package is required for Excel files.")
    data <- pp_read_excel_table(path, sheet, text_numbers, keep_summary, first_row)
  } else if (extension == "csv") {
    if (!decimal %in% c("auto", ".", ",")) pp_stop("Select a decimal mark.")
    lines <- pp_csv_lines(path)
    if (separator == "auto") {
      # Semicolon before comma: in 1;10,5 both split every row alike and the comma is the decimal mark.
      candidates <- c(";", "\t", ",")
      counts <- vapply(candidates, function(sep) {
        connection <- textConnection(utils::head(lines, 10L), encoding = "UTF-8")
        on.exit(close(connection))
        values <- tryCatch(utils::count.fields(connection, sep = sep, quote = '"'), error = function(e) 1L)
        values <- values[is.finite(values)]
        if (!length(values)) return(0)
        if (values[1] > 1L && all(values == values[1])) values[1] else if (all(values == 1L)) 1 else 0
      }, numeric(1))
      separator <- candidates[which.max(counts)]
    }
    if (separator == "tab") separator <- "\t"
    if (!separator %in% c(",", ";", "\t")) pp_stop("Select a supported CSV separator.")
    if (separator == decimal) pp_stop("The CSV separator and decimal mark must be different.")
    text <- pp_csv_summary(pp_read_csv_table(lines, separator, na.strings = c("", "NA", "NaN"), fill = FALSE, first_row = first_row), keep_summary)
    read <- function(mark) pp_csv_types(text, mark, first_is_code)
    mark <- if (decimal == ",") "," else "."
    data <- read(mark)
    # Detect automatically: semicolon and tab files whose text columns hold numbers such as 10,5 use the decimal
    # comma (Turkish and other European Excel exports). The comma is used only if it turns at least one more
    # column into numbers and keeps every column that was numeric with the point.
    if (decimal == "auto" && separator != ",") {
      if (any(vapply(data, pp_comma_numbers, logical(1)))) {
        comma <- read(",")
        before <- vapply(data, is.numeric, logical(1))
        after <- vapply(comma, is.numeric, logical(1))
        if (all(after[before]) && sum(after) > sum(before)) { data <- comma; mark <- "," }
      }
    }
    attr(data, "pp_decimal") <- mark
  } else pp_stop("Upload an .xlsx or .csv file.")
  if (!ncol(data)) pp_stop("The file contains no columns.")
  # A table of names often has an empty corner. Excel files name such a column after its letter, too.
  if (first_is_code && !nzchar(trimws(names(data)[1L]))) names(data)[1L] <- "Column A"
  if (anyNA(names(data)) || any(!nzchar(trimws(names(data)))) || anyDuplicated(names(data))) {
    pp_stop("Column names must be non-empty and unique. Correct the file headers.")
  }
  if (!nrow(data)) pp_stop("The file has column names but no data rows.")
  numeric_columns <- vapply(data, function(x) is.numeric(x) && !inherits(x, c("Date", "POSIXt")) && any(is.finite(x)), logical(1))
  # A column of numbers with a few wrong cells is let in, so the module can name the cell to correct.
  if (!any(numeric_columns) && is.null(pp_wrong_number(data)) && !length(attr(data, "pp_unclear"))) {
    where <- if (extension == "xlsx" && length(sheet)) sprintf("Worksheet '%s'", sheet) else "The file"
    zeros <- attr(data, "pp_zero_codes")
    if (length(zeros)) pp_stop(sprintf(paste("%s has no numeric data column. Column %s holds numbers with leading zeros (such as %s), so it is read as codes.",
      "If these are quantities, write them without the zeros or name the column Demand."), where, zeros[1L],
      grep("^[+-]?0[0-9]", data[[zeros[1L]]], value = TRUE)[1L]))
    pp_stop(sprintf(paste("%s has no numeric data column (found: %s). It looks like a calculation template, not a time series.",
                          "Load a table with one row per period, for example Period | Demand. If the values come from formulas, save the file in Excel first."),
                    where, paste(utils::head(names(data), 4L), collapse = ", ")))
  }
  data
}

# Text period columns that hold calendar dates: ISO days (2026-01-31), ISO months (2026-01) or
# day-first dates with dots (31.01.2026), as Turkish Excel writes them to CSV files.
# Returns NULL for any other text; invalid dates in a recognised layout become NA.
# When more than half of the values share one of the date forms, the others are invalid dates (NA), so one wrong
# cell in a date column is named instead of turning the whole column into labels. Times (2026-01-31 21:00) are read
# in UTC, as Excel times are, and give date-times.
pp_date_forms <- c("%Y-%m-%d" = "^\\d{4}([-/])\\d{2}\\1\\d{2}$", "%Y-%m" = "^\\d{4}-\\d{2}$", "%d.%m.%Y" = "^\\d{1,2}\\.\\d{1,2}\\.\\d{4}$",
  "%Y-%m-%d %H:%M" = "^\\d{4}([-/])\\d{2}\\1\\d{2}[ T]\\d{1,2}:\\d{2}(:\\d{2})?(Z)?$")
pp_read_time <- function(text) {
  text <- sub("Z$", "", sub("T", " ", gsub("/", "-", trimws(text), fixed = TRUE), fixed = TRUE))
  short <- grepl("^[^:]*:[^:]*$", text)
  text[short] <- paste0(text[short], ":00")
  as.POSIXct(strptime(text, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
}
pp_text_dates <- function(values) {
  if (!is.character(values)) return(NULL)
  text <- trimws(values)
  present <- text[!is.na(text) & nzchar(text)]
  for (form in names(pp_date_forms)) {
    if (sum(grepl(pp_date_forms[[form]], present)) <= length(present) / 2) next
    text[!grepl(pp_date_forms[[form]], text)] <- NA
    if (form == "%Y-%m-%d %H:%M") return(pp_read_time(text))
    if (form == "%Y-%m") return(as.Date(ifelse(is.na(text), NA, paste0(text, "-01")), format = "%Y-%m-%d"))
    return(as.Date(gsub("/", "-", text, fixed = TRUE), format = form))
  }
  NULL
}

# labels: one per row plus the next period. future: labels of the next `ahead` periods (the first is the
# same next-period label), used for forecasts several periods ahead.
# A message about single rows carries their numbers, so the data box can add the cells of the worksheet.
pp_row_stop <- function(message, rows, kind = "pp_row_error") stop(structure(class = c(kind, "pp_row_error", "error", "condition"),
  list(message = message, call = NULL, rows = rows)))
pp_index <- function(values, n, unit = "period", ahead = 1L) {
  if (is.null(values) || !n) return(list(labels = as.character(seq_len(n + 1L)), future = as.character(n + seq_len(ahead)),
                                  order = seq_len(n), note = "Row order is used as the period order."))
  if (length(values) != n) pp_stop(sprintf("The period column has %d values for %d observations.", length(values), n))
  missing <- which(is.na(values) | (is.character(values) & !nzchar(trimws(values))))
  if (length(missing)) pp_row_stop(sprintf("The period is missing in %s. Enter it, or choose 'Use row order'.", pp_row_list(missing)), missing, "pp_missing_period")
  note <- ""
  parsed <- pp_text_dates(values)
  digits <- is.character(values) && all(grepl("^[0-9]{1,15}$", trimws(values)))
  if (!is.null(parsed)) {
    bad <- which(is.na(parsed))
    if (length(bad)) pp_row_stop(sprintf("The period column contains an invalid calendar date in row %d (%s). Write it like the other rows (%s), or choose 'Use row order'.",
      bad[1], values[bad[1]], values[!is.na(parsed)][1]), bad[1])
    values <- parsed
  }
  if (inherits(values, c("Date", "POSIXt"))) {
    if (unit == "period") pp_stop("Select a calendar interval for the date/time period column.")
    if (unit %in% c("month", "quarter", "year")) {
      year <- as.integer(format(values, "%Y"))
      month <- as.integer(format(values, "%m"))
      index <- if (unit == "year") year else if (unit == "quarter") year * 4L + (month - 1L) %/% 3L else year * 12L + month - 1L
      step <- 1
      # History and forecast rows share one label format: 2026, 2026 Q2 or 2026-04.
      label_of <- function(i) if (unit == "year") as.character(i) else if (unit == "quarter") {
        sprintf("%d Q%d", i %/% 4L, i %% 4L + 1L)
      } else sprintf("%d-%02d", i %/% 12L, i %% 12L + 1L)
      labels <- label_of(index)
    } else {
      index <- as.numeric(as.POSIXct(values, tz = "UTC"))
      step <- switch(unit, hour = 3600, day = 86400, week = 604800,
                     pp_stop("Select a supported calendar interval."))
      pattern <- if (unit == "hour") "%Y-%m-%d %H:%M" else "%Y-%m-%d"
      label_of <- function(i) format(as.POSIXct(i, origin = "1970-01-01", tz = "UTC"), pattern, tz = "UTC")
      labels <- if (inherits(values, "POSIXt") && unit == "hour") format(values, "%Y-%m-%d %H:%M") else format(values, "%Y-%m-%d")
    }
  } else if (is.numeric(values) || digits) {
    if (!digits && any(!is.finite(values))) pp_row_stop("The period column must contain finite numbers, dates or text labels.", which(!is.finite(values)))
    index <- as.numeric(values)
    # Numbers stored as text (001, 002) keep their labels and are checked like numbers.
    labels <- if (digits) trimws(values) else as.character(values)
    if (digits) note <- "The periods are numbers stored as text. Their numeric order is used and the labels stay as written."
    # The step is the most frequent spacing (the smaller one on a tie), so one missing period does not shift it.
    step <- if (n >= 2L) {
      gaps <- signif(diff(sort(index)), 10)
      counts <- tabulate(match(gaps, unique(gaps)))
      min(unique(gaps)[counts == max(counts)])
    } else 1
    width <- if (digits && any(grepl("^0[0-9]", labels))) max(nchar(labels)) else 0L
    label_of <- function(i) if (width) formatC(i, width = width, format = "d", flag = "0", big.mark = "") else as.character(i)
  } else {
    # Any other text (Jan-49, 2020 W05, Week 1): the labels are shown as they are and the rows define the order.
    labels <- trimws(as.character(values))
    last <- tail(labels, 1L)
    note <- "Period labels are text, so row order is used as the period order; gaps and duplicates are not checked."
    # A mostly numeric column with a few words: a repeated number is still a repeated period, and the word is named.
    numbers <- suppressWarnings(as.numeric(labels))
    if (sum(!is.na(numbers)) > n / 2) {
      repeated <- which(duplicated(numbers) & !is.na(numbers))
      if (length(repeated)) pp_row_stop(sprintf(paste("Duplicate periods were found: %s appears in rows %d and %d. Resolve duplicates before forecasting,",
        "or choose 'Use row order' if this column is not a unique period index."), labels[repeated[1]], match(numbers[repeated[1]], numbers), repeated[1]),
        c(match(numbers[repeated[1]], numbers), repeated[1]))
      if (anyNA(numbers)) note <- sprintf("Row %d of the period column holds text (%s) between numbers. %s", which(is.na(numbers))[1], labels[is.na(numbers)][1], note)
    }
    future <- c(paste("After", last), if (ahead > 1L) sprintf("After %s (+%d)", last, seq.int(2L, ahead)))
    return(list(labels = c(labels, future[1]), future = future, order = seq_len(n),
                note = note))
  }
  repeated <- anyDuplicated(index)
  if (repeated) pp_row_stop(sprintf(paste("Duplicate periods were found: %s appears in rows %d and %d. Resolve duplicates before forecasting,",
                                      "or choose 'Use row order' if this column is not a unique period index."),
                                labels[repeated], match(index[repeated], index), repeated), c(match(index[repeated], index), repeated))
  ordering <- order(index)
  if (!identical(ordering, seq_len(n))) {
    down <- which(diff(index) < 0)[1]
    pp_row_stop(sprintf(paste("Periods are not in ascending order: row %d (%s) comes after %s. Use 'Sort by period' if the rows",
                          "are shuffled, or 'Use row order' if this column restarts (for example a month number in each new year)."),
                    down + 1L, labels[down + 1L], labels[down]), down + 1L)
  }
  if (n >= 2L) {
    gap <- which(abs(diff(index) - step) > max(1e-8, abs(step) * 1e-7))
    if (length(gap)) pp_row_stop(sprintf(paste("The periods are irregular or one is missing: row %d is %s, but %s was expected after %s.",
                                           "Correct the row or add the missing period."),
                                     gap[1] + 1L, labels[gap[1] + 1L], label_of(index[gap[1]] + step), labels[gap[1]]), gap[1] + 1L)
  }
  future <- label_of(tail(index, 1L) + step * seq_len(ahead))
  list(labels = c(labels, future[1]), future = future, order = ordering, note = note)
}
pp_row_list <- function(rows) {
  shown <- utils::head(rows, 12L)
  if (length(rows) == 1L) return(paste("row", rows))
  paste0("rows ", paste(utils::head(shown, -1L), collapse = ", "), if (length(rows) > length(shown)) paste0(", ", tail(shown, 1L), " and more") else paste(" and", tail(shown, 1L)))
}

pp_is_date_like <- function(values) {
  if (inherits(values, c("Date", "POSIXt"))) return(TRUE)
  !is.null(pp_text_dates(values))
}

# The period column suggested for a new table: a column named like a period (Period, Date, Month, Tarih, ...)
# that indexes the rows. Calendar dates come first. A named column whose values are unique is still suggested
# when it fails the period checks, so the status reports unsorted or missing periods instead of hiding them
# behind row order. Columns that repeat values only on their own (Year next to Month) give row order.
pp_period_names <- c("period", "date", "time", "t", "hour", "day", "week", "month", "quarter", "year",
                     "donem", "dönem", "tarih", "ay", "hafta", "yil", "yıl", "ceyrek", "çeyrek")

pp_guess_period_column <- function(data, previous = NULL) {
  columns <- names(data)
  passes <- function(column) {
    values <- data[[column]]
    !inherits(tryCatch(pp_index(values, length(values), pp_guess_time_unit(values)), error = identity), "error")
  }
  if (length(previous) == 1L && !is.na(previous) && previous %in% columns && passes(previous)) return(previous)
  candidates <- columns[tolower(trimws(columns)) %in% pp_period_names]
  if (!length(candidates)) return("")
  passing <- candidates[vapply(candidates, passes, logical(1))]
  if (length(passing)) {
    dated <- passing[vapply(passing, function(column) pp_is_date_like(data[[column]]), logical(1))]
    return(if (length(dated)) dated[1] else passing[1])
  }
  unique_values <- candidates[!vapply(candidates, function(column) anyDuplicated(data[[column]]) > 0L, logical(1))]
  if (length(unique_values)) return(unique_values[1])
  if (length(candidates) > 1L && !anyDuplicated(data[candidates])) "" else candidates[1]
}

# Suggests the calendar interval from the median spacing of a date/time period column.
pp_guess_time_unit <- function(values) {
  if (!pp_is_date_like(values)) return("period")
  if (is.character(values)) values <- pp_text_dates(values)
  times <- sort(unique(as.numeric(as.POSIXct(values[!is.na(values)], tz = "UTC"))))
  if (length(times) < 2L) return("month")
  days <- stats::median(diff(times)) / 86400
  if (days < 0.5) "hour" else if (days < 4) "day" else if (days < 15) "week" else if (days < 60) "month" else if (days < 200) "quarter" else "year"
}

# The Data source box of Forecasting: the series and period columns, and the table itself behind "Check or edit data".
# shared = FALSE adds an upload of its own, for use without the shared files.
data_management_ui <- function(id, shared = FALSE) {
  ns <- shiny::NS(id)
  shiny::div(class = "pp-source-data",
    if (!shared) shiny::fileInput(ns("file"), "Excel (.xlsx) or CSV file", accept = c(".xlsx", ".csv"), placeholder = "No file selected"),
    shiny::div(class = "pp-source-columns",
      shiny::uiOutput(ns("excel_sheet_ui")),
      shiny::selectInput(ns("target"), "Series to forecast", choices = "Demand"),
      shiny::selectInput(ns("period_column"), "Period column",
        choices = c("Use row order" = "", "Period"), selected = "Period", selectize = FALSE),
      shiny::conditionalPanel("output.period_is_date == 'yes'", ns = ns,
        shiny::selectInput(ns("time_unit"), "Calendar interval",
          c("Numeric periods / row order" = "period", "Hourly" = "hour", "Daily" = "day", "Weekly" = "week", "Monthly" = "month", "Quarterly" = "quarter", "Yearly" = "year")))),
    shiny::uiOutput(ns("status")),
    shiny::uiOutput(ns("left_out")),
    shiny::tagAppendAttributes(id = ns("editor"), pp_more("Check or edit data", open = TRUE,
      shiny::uiOutput(ns("summary")),
      shiny::div(class = "pp-row-actions",
        shiny::actionButton(ns("add_row"), "Add row", icon = shiny::icon("plus"), class = "btn-sm"),
        shiny::actionButton(ns("sort_rows"), "Sort by period", icon = shiny::icon("sort"), class = "btn-sm"),
        shiny::actionButton(ns("delete_rows"), "Delete selected", icon = shiny::icon("trash"), class = "btn-sm pp-btn-danger"),
        pp_help("Double-click a cell to edit it. Edits are used in Forecasting only, and the uploaded file does not change.",
          "Every row needs a demand value. Use Sort by period if the rows are out of order.")),
      DT::DTOutput(ns("table")),
      shiny::conditionalPanel("output.file_kind == 'csv'", ns = ns, pp_more("CSV import settings",
        shiny::div(class = "pp-source-columns",
          shiny::selectInput(ns("separator"), "CSV separator", c("Detect automatically" = "auto", "Comma" = ",", "Semicolon" = ";", "Tab" = "tab")),
          shiny::selectInput(ns("decimal"), "CSV decimal mark", c("Detect automatically" = "auto", "Point (.)" = ".", "Comma (,)" = ",")))))))
  )
}

data_management_server <- function(id, library = NULL, reset = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    rv <- shiny::reactiveValues(data = data.frame(Period = numeric(), Demand = numeric()),
                                revision = 0L, redraw = 0L, uploads = 0L, import_error = NULL, source = NULL, pending_delete = integer(),
                                pending_delete_revision = NA_integer_)
    source_file <- pp_source_server(input, session, library, "forecasting", empty = "Enter rows manually")
    worksheet <- pp_sheet_server(input, session, source_file, "forecasting", "sheet")
    file_sheet <- worksheet$sheet
    file_key <- shiny::reactive(if (is.null(source_file())) "manual" else paste(c(source_file()$datapath, file_sheet()), collapse = "|"))
    keep_summary <- pp_left_out_server(input, output, session, file_key,
      function() structure(list(), pp_no_header = rv$source$no_header, pp_left_out = rv$source$left_out, pp_summary_kept = rv$source$summary_kept,
        pp_first_row = rv$source$first_row, pp_titles = rv$source$titles))
    first_row <- attr(keep_summary, "first_row")
    upload_key <- shiny::reactive({
      file <- source_file()
      if (is.null(file)) return(NULL)
      if (tolower(tools::file_ext(file$name)) == "xlsx") {
        list(file$datapath, file_sheet(), keep_summary(), first_row())
      } else list(file$datapath, input$separator, input$decimal, keep_summary(), first_row())
    })
    # Edited rows of every file, so switching between files does not lose them.
    edited <- list()
    current_key <- "manual"
    keep_edits <- function() if (!is.null(current_key)) edited[[current_key]] <<- list(data = rv$data, source = rv$source, target = input$target)
    output$excel_sheet_ui <- shiny::renderUI({
      file <- source_file()
      if (is.null(file) || tolower(tools::file_ext(file$name)) != "xlsx") return(NULL)
      if (!length(worksheet$sheets())) return(shiny::p("Excel worksheets could not be read."))
      worksheet$ui(always = TRUE)
    })
    output$file_kind <- shiny::renderText({
      if (is.null(source_file())) "none" else tolower(tools::file_ext(source_file()$name))
    })
    output$period_is_date <- shiny::renderText({
      period <- input$period_column
      if (!is.null(period) && nzchar(period) && period %in% names(rv$data) && pp_is_date_like(rv$data[[period]])) "yes" else "no"
    })
    shiny::outputOptions(output, "file_kind", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "period_is_date", suspendWhenHidden = FALSE)
    # A manual interval choice is kept for the same data; a new upload always starts from its own guess.
    sync_time_unit <- function(data, period, new_upload = FALSE) {
      # Row order has no calendar, so a hidden interval left over from an earlier date column is cleared.
      guess <- if (is.null(period) || !nzchar(period) || !period %in% names(data)) "period" else pp_guess_time_unit(data[[period]])
      current <- input$time_unit
      if (new_upload || guess == "period" || is.null(current) || current == "period") {
        if (!identical(current, guess)) shiny::updateSelectInput(session, "time_unit", selected = guess)
      }
      invisible()
    }
    # A demand column that holds a wrong cell is never replaced by another number column such as Price.
    # The series then stays empty until the user corrects the cell or chooses a series.
    update_target <- function(data, period, selected) {
      numeric_columns <- names(data)[vapply(data, function(x) is.numeric(x) && !inherits(x, c("Date", "POSIXt")), logical(1))]
      candidates <- setdiff(numeric_columns, period)
      if (is.null(selected) || !selected %in% candidates) {
        demand <- pp_demand_column(data, period)
        # Without column names nothing tells the demand from the periods, so the user chooses.
        selected <- if (isTRUE(rv$source$no_header)) character() else if (length(demand)) intersect(demand, candidates)
          else if (is.null(pp_wrong_number(data, period))) utils::head(candidates, 1L) else character()
      }
      shiny::updateSelectInput(session, "target", selected = if (length(selected)) selected else "",
        choices = if (length(selected)) candidates else c("Choose a series" = "", stats::setNames(candidates, candidates)))
    }
    # The table opens by itself for manual entry and closes once a file supplies the rows.
    show_editor <- function(open) session$sendCustomMessage("pp-open", list(id = session$ns("editor"), open = open))
    resets <- 0L
    reset_count <- shiny::reactive(if (is.function(reset)) reset() else 0L)
    shiny::observeEvent({ reset_count(); upload_key() }, {
      file <- source_file()
      if (reset_count() == resets) keep_edits()
      else { resets <<- reset_count(); edited <<- list() }
      key <- if (is.null(file)) "manual" else paste(unlist(upload_key()), collapse = "|")
      known <- if (is.null(library)) NULL else edited[[key]]
      result <- if (!is.null(known)) known$data
        else if (is.null(file)) data.frame(Period = numeric(), Demand = numeric())
        else tryCatch(pp_read_dataset(file$datapath, file$name,
                                      file_sheet(), input$separator, input$decimal, keep_summary = keep_summary(), first_row = first_row()), error = identity)
      current_key <<- if (inherits(result, "error")) NULL else key
      if (inherits(result, "error")) {
        rv$import_error <- paste("Import failed:", conditionMessage(result), "The previous table is retained; forecasting is blocked until a valid file is loaded.")
      } else {
        rv$data <- result
        rv$redraw <- rv$redraw + 1L
        rv$uploads <- rv$uploads + 1L
        rv$import_error <- NULL
        rv$source <- if (!is.null(known)) known$source else if (!is.null(file)) list(name = file$name,
                          sheet = if (tolower(tools::file_ext(file$name)) == "xlsx") file_sheet() else NULL,
                          header_row = attr(result, "pp_header_row"), no_header = attr(result, "pp_no_header"),
                          note_rows = attr(result, "pp_note_rows"),
                          left_out = attr(result, "pp_left_out"), summary_kept = attr(result, "pp_summary_kept"),
                          first_row = attr(result, "pp_first_row"), titles = attr(result, "pp_titles"),
                          unclear = attr(result, "pp_unclear"), zero_codes = attr(result, "pp_zero_codes"),
                          rows = attr(result, "pp_rows"), letters = attr(result, "pp_letters"),
                          text_numbers = attr(result, "pp_text_numbers"), skipped_rows = attr(result, "pp_skipped_rows"),
                          decimal = attr(result, "pp_decimal"),
                          decimal_detected = identical(input$decimal, "auto") || tolower(tools::file_ext(file$name)) == "xlsx")
        columns <- names(result)
        headers <- tolower(columns)
        day_column <- columns[match("day", headers)]
        cars_column <- columns[match("cars", headers)]
        # A series chosen for an earlier file is not a choice for this one.
        target <- known$target
        if (!is.na(day_column) && !is.na(cars_column)) {
          period <- day_column
          target <- cars_column
        } else {
          period <- pp_guess_period_column(result, previous = input$period_column)
        }
        shiny::updateSelectInput(session, "period_column",
          choices = c("Use row order" = "", stats::setNames(columns, columns)), selected = period)
        update_target(result, period, target)
        sync_time_unit(result, period, new_upload = TRUE)
      }
      rv$revision <- rv$revision + 1L
      show_editor(is.null(file))
    }, ignoreNULL = is.null(library), ignoreInit = !is.null(library))
    shiny::observeEvent(input$period_column, {
      update_target(rv$data, input$period_column, input$target)
      sync_time_unit(rv$data, input$period_column)
    }, ignoreInit = TRUE)
    output$table <- DT::renderDT({
      rv$redraw
      DT::datatable(shiny::isolate(rv$data), callback = pp_edit_callback(session$ns("table")),
                    rownames = FALSE, editable = "cell", selection = "multiple",
                    class = "compact stripe hover pp-data-table",
                    options = list(pageLength = 12L, scrollX = TRUE, dom = "tip", order = list(),
                                   language = list(emptyTable = "No rows yet. Choose a file or use Add row.")))
    }, server = FALSE)
    shiny::observeEvent(input$table_cell_edit, {
      info <- input$table_cell_edit
      data <- rv$data
      row <- info$row
      column <- info$col + 1L
      if (!length(row) || row < 1L || row > nrow(data) || column < 1L || column > ncol(data)) return()
      original <- data[[column]]
      value <- info$value
      converted <- tryCatch({
        if (!nzchar(trimws(value))) NA else if (inherits(original, "Date")) as.Date(value) else if (inherits(original, "POSIXt")) pp_typed_time(value) else if (is.numeric(original)) as.numeric(value) else as.character(value)
      }, warning = function(w) NA, error = function(e) NA)
      if (nzchar(trimws(value)) && is.na(converted)) {
        shiny::showNotification("The cell value is incompatible with this column's type. The edit was not applied.", type = "error")
        pp_show_cell(session, "table", info, original[row])
        rv$revision <- rv$revision + 1L
        return()
      }
      series <- is.character(original) && !identical(names(data)[column], input$period_column)
      if (series && !is.na(converted)) converted <- pp_typed_text(original, row, converted)
      data[row, column] <- converted
      # A text column becomes numeric once its last wrong value is corrected. Codes such as 007 stay text.
      if (series) {
        data[[column]] <- pp_edited_column(data[[column]], names(data)[column], names(data)[column] %in% rv$source$unclear)
        if (is.numeric(data[[column]])) update_target(data, input$period_column, if (nzchar(input$target %||% "")) input$target else names(data)[column])
      }
      rv$data <- data
      pp_show_cell(session, "table", info, data[[column]][row])
      rv$revision <- rv$revision + 1L
    })
    shiny::observeEvent(input$add_row, {
      data <- rv$data
      row <- data[NA_integer_, , drop = FALSE]
      row[] <- lapply(row, function(x) { x[] <- NA; x })
      period <- input$period_column
      if (is.null(period) || !nzchar(period)) period <- if ("Period" %in% names(data)) "Period" else ""
      digits <- nzchar(period) && is.character(data[[period]]) && nrow(data) > 0L && all(grepl("^[0-9]{1,15}$", trimws(data[[period]])))
      if (digits || (nzchar(period) && is.numeric(data[[period]]) && !inherits(data[[period]], c("Date", "POSIXt")))) {
        # Continue the regular numeric sequence that pp_index() validates; never guess across gaps.
        existing <- data[[period]]
        row[[period]] <- if (!length(existing)) {
          1
        } else {
          tryCatch({
            idx <- pp_index(existing, length(existing), "period")
            if (digits) tail(idx$labels, 1L) else as.numeric(tail(idx$labels, 1L))
          }, error = function(e) NA)
        }
        if (is.na(row[[period]])) {
          shiny::showNotification("The period sequence is irregular, so the new period was left empty. Enter it manually.",
                                  type = "warning")
        }
      }
      rv$data <- rbind(data, row)
      if (length(rv$source$rows)) rv$source$rows <- c(rv$source$rows, NA_integer_)
      rownames(rv$data) <- NULL
      rv$redraw <- rv$redraw + 1L
      rv$revision <- rv$revision + 1L
    })
    shiny::observeEvent(input$delete_rows, {
      selected <- input$table_rows_selected
      if (!length(selected)) { shiny::showNotification("Select rows to delete.", type = "message"); return() }
      rv$pending_delete <- selected
      rv$pending_delete_revision <- rv$revision
      shiny::showModal(shiny::modalDialog(title = "Confirm row deletion",
        sprintf("Delete %d selected row(s)?", length(selected)),
        footer = shiny::tagList(shiny::modalButton("Cancel"),
          shiny::actionButton(session$ns("confirm_delete"), "Delete rows", class = "btn-danger"))))
    })
    shiny::observeEvent(input$confirm_delete, {
      shiny::removeModal()
      selected <- rv$pending_delete
      if (!identical(rv$pending_delete_revision, rv$revision)) {
        rv$pending_delete <- integer()
        shiny::showNotification("The dataset changed while confirmation was open. Select the rows again.", type = "warning")
        return()
      }
      if (length(selected)) {
        rv$data <- rv$data[-selected, , drop = FALSE]
        if (length(rv$source$rows)) rv$source$rows <- rv$source$rows[-selected]
        rv$redraw <- rv$redraw + 1L
        rv$revision <- rv$revision + 1L
        rv$pending_delete <- integer()
      }
    })
    shiny::observeEvent(input$sort_rows, {
      if (is.null(input$period_column) || !nzchar(input$period_column)) {
        shiny::showNotification("Select a period column before sorting.", type = "message"); return()
      }
      if (inherits(tryCatch(bundle(), error = identity), "error") && !tolower(trimws(input$period_column)) %in% pp_period_names) {
        shiny::showNotification("Check the Period column first. Sorting by another column would mix up the order of the data.", type = "warning"); return()
      }
      keys <- rv$data[[input$period_column]]
      dates <- pp_text_dates(keys)
      if (anyNA(dates[!is.na(keys)])) {
        shiny::showNotification("The period column contains an invalid date. Correct it before sorting.", type = "warning"); return()
      }
      if (!is.null(dates)) keys <- dates
      else if (is.character(keys) && all(grepl("^[0-9]{1,15}$", trimws(keys[!is.na(keys)])))) keys <- as.numeric(keys)
      else if (is.character(keys)) {
        shiny::showNotification("Text period labels have no calendar order, so the rows were not sorted. Arrange them in the file, or use a date or number column.", type = "warning")
        return()
      }
      sorted <- order(keys, na.last = TRUE)
      rv$data <- rv$data[sorted, , drop = FALSE]
      if (length(rv$source$rows)) rv$source$rows <- rv$source$rows[sorted]
      rownames(rv$data) <- NULL
      rv$redraw <- rv$redraw + 1L
      rv$revision <- rv$revision + 1L
    })
    # Where rows of the table stand in the uploaded file: " (plan.xlsx, sheet Data, cell B5)". Rows added by hand
    # and the rows of a CSV have no cell, and a table typed by hand gives no place at all.
    place <- function(rows, column) {
      source <- rv$source
      sheet_rows <- if (length(source$rows) == nrow(rv$data)) source$rows[rows]
      sheet_rows <- sheet_rows[!is.na(sheet_rows)]
      letter <- if (column %in% names(source$letters)) source$letters[[column]]
      cells <- if (length(letter) && length(sheet_rows)) paste0(letter, utils::head(sheet_rows, 12L))
      parts <- c(source$name, if (length(source$sheet)) paste("sheet", source$sheet),
        if (length(cells)) paste(if (length(cells) == 1L) "cell" else "cells", paste(cells, collapse = ", ")))
      if (length(parts)) sprintf(" (%s)", paste(parts, collapse = ", ")) else ""
    }
    bundle <- shiny::reactive({
      if (!is.null(rv$import_error)) pp_stop(rv$import_error)
      if (!nrow(rv$data)) pp_stop("Choose a file, or add rows under Check or edit data.")
      if (is.null(input$target) || !input$target %in% names(rv$data) || !is.numeric(rv$data[[input$target]])) {
        commas <- names(rv$data)[vapply(rv$data, pp_comma_numbers, logical(1))]
        demand <- pp_demand_column(rv$data, input$period_column)
        unclear <- setdiff(intersect(rv$source$unclear, names(rv$data)), input$period_column)
        unclear <- Filter(function(name) is.character(rv$data[[name]]) && any(grepl(pp_unclear_number, trimws(rv$data[[name]]))), unclear)
        if (length(demand)) unclear <- intersect(demand, unclear)
        if (length(unclear)) {
          cell <- which(grepl(pp_unclear_number, trimws(rv$data[[unclear[1L]]])))[1L]
          text <- trimws(rv$data[[unclear[1L]]][cell])
          pp_stop(sprintf(paste('Column %s holds the text %s in row %d%s, which can mean %s or %s. Correct it under Check or edit data,',
            "or store the cells of this column as numbers in Excel and upload the file again."), unclear[1L], text, cell, place(cell, unclear[1L]),
            format(as.numeric(sub(",", ".", text, fixed = TRUE)), digits = 15), gsub("[.,]", "", text)))
        }
        wrong <- if (length(demand) && !demand %in% commas) pp_wrong_cell(rv$data, demand)
        if (is.null(wrong)) wrong <- pp_wrong_number(rv$data, input$period_column)
        if (!is.null(wrong)) {
          others <- setdiff(names(rv$data)[vapply(rv$data, function(x) is.numeric(x) && !inherits(x, c("Date", "POSIXt")), logical(1))], input$period_column)
          pp_stop(sprintf('Column %s is not numeric: row %d holds "%s"%s. Correct it under Check or edit data%s.', wrong$column, wrong$row, wrong$value, place(wrong$row, wrong$column),
            if (length(others)) ", or choose another series" else ""))
        }
        if (isTRUE(rv$source$no_header)) pp_stop("This file has no column names. Choose the series to forecast and its period column, or add a header row such as Period | Demand.")
        pp_stop(paste0("Choose a numeric series to forecast.", if (length(commas) && identical(tolower(tools::file_ext(rv$source$name)), "xlsx")) {
          example <- grep(",", rv$data[[commas[1]]], fixed = TRUE, value = TRUE)[1L]
          sprintf(paste(" Column %s holds text such as %s, which can mean %s or %s. In Excel, store these cells as numbers and upload the file again."),
            commas[1], example, sub(",", ".", example, fixed = TRUE), sub(",", "", example, fixed = TRUE))
        } else if (length(rv$source$zero_codes)) {
          sprintf(" Column %s holds numbers with leading zeros, so it is read as codes. If these are quantities, write them without the zeros.", rv$source$zero_codes[1L])
        } else if (length(commas)) sprintf(paste(
          " Column %s holds numbers with a decimal comma (such as 10,5); set the CSV decimal mark to",
          "Comma (,) or Detect automatically."), commas[1]) else ""))
      }
      y <- pp_series(rv$data[[input$target]])
      values <- if (is.null(input$period_column) || !nzchar(input$period_column)) NULL else rv$data[[input$period_column]]
      index <- tryCatch(pp_index(values, length(y), input$time_unit, ahead = pp_ahead_max), error = function(e) {
        name <- input$period_column
        # An empty period is named whatever the column is called.
        if (inherits(e, "pp_missing_period")) pp_stop(sub(". Enter it, or", sprintf("%s. Enter it under Check or edit data, or", place(e$rows, name)),
          sprintf("Period column '%s'. %s", name, conditionMessage(e)), fixed = TRUE))
        # A column such as Demand chosen by mistake is the usual cause.
        if (!tolower(trimws(name)) %in% pp_period_names) pp_stop(sprintf(
          "'%s' is chosen as the Period column, but its values are not regular periods. Choose the column that holds the periods, or Use row order.", name))
        pp_stop(sprintf("Period column '%s'%s. %s", name, if (length(e$rows)) place(e$rows, name) else "", conditionMessage(e)))
      })
      list(y = y, name = input$target, labels = index$labels, future = index$future, note = index$note,
           revision = rv$revision, period_column = input$period_column, time_unit = input$time_unit,
           calendar = if (!is.null(values) && pp_is_date_like(values)) input$time_unit else "period",
           upload = rv$uploads)
    })
    output$status <- shiny::renderUI({
      state <- tryCatch(bundle(), error = identity)
      if (inherits(state, "error")) {
        kind <- if (!is.null(rv$import_error)) "danger" else if (!nrow(rv$data)) "info" else "warning"
        icon <- switch(kind, danger = "circle-xmark", warning = "triangle-exclamation", "circle-info")
        return(shiny::div(class = paste0("alert alert-", kind, " pp-status"), role = "alert",
                          shiny::icon(icon), shiny::span(conditionMessage(state))))
      }
      shiny::div(class = "alert alert-success pp-status", role = "status", shiny::icon("circle-check"),
                 shiny::span(sprintf("%d observations ready. %s", length(state$y), state$note)))
    })
    output$summary <- shiny::renderUI({
      data <- rv$data
      if (!nrow(data) && is.null(rv$source)) return(NULL)
      source <- rv$source
      chips <- list()
      if (!is.null(source)) {
        chips <- c(chips, list(shiny::span(class = "pp-chip", shiny::icon("file"), source$name)))
        if (!is.null(source$sheet)) chips <- c(chips, list(shiny::span(class = "pp-chip", shiny::icon("table"), paste("Sheet:", source$sheet))))
        if (!is.null(source$header_row) && source$header_row > 1L) {
          chips <- c(chips, list(shiny::span(class = "pp-chip pp-chip-note", shiny::icon("arrow-down"),
                                             sprintf("Header detected in row %d", source$header_row))))
        }
        if (length(source$skipped_rows)) {
          chips <- c(chips, list(shiny::span(class = "pp-chip pp-chip-note", sprintf("Row%s %s above the header not imported",
            if (length(source$skipped_rows) == 1L) "" else "s", paste(utils::head(source$skipped_rows, 5L), collapse = ", ")))))
        }
        if (length(source$text_numbers)) {
          chips <- c(chips, list(shiny::span(class = "pp-chip pp-chip-note",
            sprintf("Numbers stored as text read as numbers: %s", paste(source$text_numbers, collapse = ", ")))))
        }
        if (identical(source$decimal, ",")) {
          chips <- c(chips, list(shiny::span(class = "pp-chip pp-chip-note",
            if (isTRUE(source$decimal_detected)) "Decimal comma detected: 10,5 is read as 10.5" else "Decimal comma: 10,5 is read as 10.5")))
        }
        if (length(source$note_rows)) {
          chips <- c(chips, list(shiny::span(class = "pp-chip pp-chip-note", shiny::icon("note-sticky"),
            sprintf("%d note row%s below the table not imported (sheet row%s %s)", length(source$note_rows),
                    if (length(source$note_rows) == 1L) "" else "s", if (length(source$note_rows) == 1L) "" else "s",
                    if (length(source$note_rows) == 1L) source$note_rows else paste(range(source$note_rows), collapse = "-")))))
        }
      }
      chips <- c(chips, list(shiny::span(class = "pp-chip", sprintf("%d rows x %d columns", nrow(data), ncol(data)))))
      shiny::div(class = "pp-chips", chips)
    })
    bundle
  })
}

# A time typed into a date-time column, in the forms 2026-01-31 21:00, 2026-01-31T21:00:00Z or 2026-01-31.
pp_typed_time <- function(text) {
  text <- trimws(text)
  if (grepl(pp_date_forms[["%Y-%m-%d %H:%M"]], text)) pp_read_time(text)
  else if (grepl(pp_date_forms[["%Y-%m-%d"]], text)) pp_read_time(paste(text, "00:00"))
  else as.POSIXct(NA)
}

# The column that holds the demand by its name, or character(). The order of the names decides when there are several.
pp_demand_names <- c("demand", "talep", "sales", "satış", "satis", "failures", "cars", "value")
pp_demand_column <- function(data, period_column = NULL) {
  columns <- setdiff(names(data), period_column)
  found <- match(pp_demand_names, tolower(trimws(columns)))
  columns[utils::head(found[!is.na(found)], 1L)]
}

# Which cells of a text column are not numbers. In a column that uses the decimal comma, 10,5 is a number.
pp_not_numbers <- function(values) {
  values <- trimws(values)
  filled <- !is.na(values) & nzchar(values)
  plain <- if (pp_number_mark(values) == ",") sub(",", ".", values, fixed = TRUE) else values
  filled & is.na(suppressWarnings(as.numeric(plain)))
}

# The first cell of a text column that is not a number, or NULL.
pp_wrong_cell <- function(data, name) {
  if (!is.character(data[[name]])) return(NULL)
  wrong <- which(pp_not_numbers(data[[name]]))
  if (length(wrong)) list(column = name, row = wrong[1L], value = trimws(data[[name]][wrong[1L]]))
}

# The first value that keeps a mostly numeric column from being a number column, or NULL.
pp_wrong_number <- function(data, period_column = NULL) {
  for (name in setdiff(names(data), period_column)) {
    values <- data[[name]]
    if (!is.character(values)) next
    values <- trimws(values)
    filled <- !is.na(values) & nzchar(values)
    wrong <- pp_not_numbers(values)
    if (any(wrong) && sum(wrong) < sum(filled) / 2) return(list(column = name, row = which(wrong)[1L], value = values[which(wrong)[1L]]))
  }
  NULL
}
