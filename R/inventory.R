# Inventory Planning module (Assignment 5): ABC, EOQ and reorder point, EPQ,
# all-units quantity discount and the single-period newsvendor model.
# Calculations live in inventory_core.R; this file reads inputs and formats results.


inv_download_ui <- function(ns, prefix) shiny::uiOutput(ns(paste0(prefix, "_download_ui")))

inventory_ui <- function(id) {
  ns <- shiny::NS(id)
  abc_example <- data.frame(Item = c("Z", "X", "Y"), Demand = c(5, 8, 3), Unit_cost = c(1, 10, 5))
  breaks_example <- data.frame(Min_quantity = c(1, 150, 500), Unit_price = c(10, 9.9, 9.8))
  discrete_example <- data.frame(Demand = c(50, 100, 150), Probability = c(0.2, 0.5, 0.3))

  # A manual box is shown unless the selected file item already provides that value.
  manual_only <- function(field, ...) shiny::conditionalPanel(
    sprintf("(output.supplied || '').indexOf('|%s|') < 0", field), ns = ns, ...)

  show_in <- function(condition, ...) shiny::conditionalPanel(condition, ns = ns, ...)
  panel <- function(...) shiny::div(class = "pp-panel", ...)
  grid <- function(...) shiny::div(class = "pp-grid", ...)
  single_item <- "['eoq', 'epq', 'discount'].indexOf(input.method) >= 0"

  source <- show_in("input.method !== 'newsvendor'", shiny::div(class = "pp-panel pp-source-bar",
    shiny::selectInput(ns("library_file"), "Data source", c("Enter values manually" = ""), selectize = FALSE),
    pp_more("Add another file", shiny::fileInput(ns("file"), NULL, accept = c(".xlsx", ".csv"))),
    shiny::div(class = "pp-source-end", shiny::downloadLink(ns("template"), "Download a template (CSV)"),
      pp_help("An item list has one row per item with its code, demand and unit cost.",
        "S, h, production rate and lead time can be added per item. The boxes on the page fill in what the file does not give.")),
    shiny::div(class = "pp-source-data", shiny::uiOutput(ns("worksheet_ui")), shiny::uiOutput(ns("file_status")), shiny::uiOutput(ns("left_out")),
      show_in("output.has_items === 'yes'", pp_more("Which columns should the app read?", shiny::uiOutput(ns("mapping_ui"))),
        pp_edit_ui(ns, "edit", "Inventory Planning")))))

  item <- show_in(single_item, panel(shiny::h4("Item"),
    shiny::radioButtons(ns("item_source"), NULL, inline = TRUE, c("Enter values" = "manual", "Item from the file" = "file")),
    show_in("input.item_source === 'file'", shiny::uiOutput(ns("item_picker"))),
    grid(
      manual_only("demand", shiny::numericInput(ns("demand"), "Demand (lambda)", 1000, min = 0)),
      manual_only("unit_cost", shiny::numericInput(ns("unit_cost"), "Unit cost c", 10, min = 0)),
      manual_only("order_cost", shiny::numericInput(ns("order_cost"), "Ordering / setup cost S per order", 10, min = 0)),
      manual_only("lead_time", show_in("input.method === 'eoq'", shiny::numericInput(ns("lead_time"), "Lead time (tau)", 63.2, min = 0))),
      manual_only("production", show_in("input.method === 'epq'", shiny::numericInput(ns("production"), "Production rate P (above the demand)", 2000, min = 0)))),
    shiny::uiOutput(ns("forecast_note")),
    manual_only("holding", shiny::div(class = "pp-grid",
      shiny::radioButtons(ns("holding_mode"), "Holding cost", c("Interest rate I x unit cost c" = "rate", "Enter h directly" = "direct")),
      show_in("input.holding_mode === 'rate'", shiny::numericInput(ns("holding_rate"), "Annual holding rate I (%)", 20, min = 0)),
      show_in("input.holding_mode === 'direct'", shiny::numericInput(ns("holding"), "Holding cost h per unit per year", 2, min = 0)))),
    shiny::uiOutput(ns("inputs_status")),
    pp_more("Values used in the calculation", shiny::uiOutput(ns("inputs_used")))))

  units <- show_in("input.method !== 'newsvendor'", panel(shiny::h4("Time units",
      pp_help("All values are converted to years before any calculation: 1 year = 52 weeks = 12 months = the working days here.")),
    grid(
      shiny::selectInput(ns("demand_unit"), "Demand is given per", inv_time_units, "year"),
      show_in("input.method === 'eoq'", shiny::selectInput(ns("lead_unit"), "Lead time is given in", inv_time_units, "day")),
      show_in("input.method === 'epq'", shiny::selectInput(ns("production_unit"), "Production rate is given per", inv_time_units, "year")),
      shiny::numericInput(ns("working_days"), "Working days per year", 250, min = 1),
      show_in("input.method !== 'abc'", shiny::selectInput(ns("display_unit"), "Show times in", inv_time_units, "day")))))

  result <- function(prefix, chart, height = "340px") panel(
    shiny::uiOutput(ns(paste0(prefix, "_summary"))),
    shiny::h4(chart), pp_chart_ui(ns, paste0(prefix, "_plot"), height),
    pp_more("Details of the policy", open = TRUE, shiny::div(class = "pp-narrow", DT::DTOutput(ns(paste0(prefix, "_table")))), inv_download_ui(ns, prefix)))

  shiny::tagList(shiny::h3("Inventory Planning"), source,
    shiny::tabsetPanel(id = ns("method"),
      shiny::tabPanel("ABC analysis", value = "abc"), shiny::tabPanel("EOQ and reorder point", value = "eoq"),
      shiny::tabPanel(shiny::span(title = "Production lot size (EPQ)", "Production lot (EPQ)"), value = "epq"), shiny::tabPanel("Quantity discount", value = "discount"),
      shiny::tabPanel(shiny::span(title = "Newsvendor (single period)", "Newsvendor"), value = "newsvendor")),
    show_in("input.method === 'abc'", panel(
      shiny::radioButtons(ns("abc_source"), "Item list", inline = TRUE, c("Table below" = "table", "Items from the file" = "file")),
      show_in("input.abc_source !== 'file'",
        facility_table_input(ns("abc_table"), "Items (code, demand, unit cost)", abc_example, row = "item")),
      shiny::div(class = "pp-inline", shiny::numericInput(ns("a_limit"), "Class A limit (% of $ volume)", 80, min = 0, max = 100, width = "240px"),
        shiny::numericInput(ns("b_limit"), "Class B limit (% of $ volume)", 95, min = 0, max = 100, width = "240px"),
        pp_help("An item is in a class when its cumulative share, including itself, is at or below the limit. The first item is always in class A, even when it alone exceeds the limit.")))),
    item, units,
    show_in("input.method === 'abc'", panel(shiny::uiOutput(ns("abc_summary")), DT::DTOutput(ns("abc_result")), inv_download_ui(ns, "abc"),
      shiny::h4("Pareto chart"), pp_chart_ui(ns, "abc_plot", "340px"))),
    show_in("input.method === 'eoq'", result("eoq", "Inventory level over time"), shiny::uiOutput(ns("eoq_all_ui"))),
    show_in("input.method === 'epq'", result("epq", "Inventory level over time")),
    show_in("input.method === 'discount'",
      panel(facility_table_input(ns("breaks"), "All-units price breaks", breaks_example, row = "price break", named = FALSE,
        help = "One row per price: the smallest order quantity for it and the unit price, in increasing quantity order.")),
      panel(shiny::uiOutput(ns("discount_summary")), DT::DTOutput(ns("discount_table")), inv_download_ui(ns, "discount"),
        shiny::h4("Annual cost curves of all prices"), pp_chart_ui(ns, "discount_plot", "360px"))),
    show_in("input.method === 'newsvendor'",
      panel(shiny::h4("Costs and starting stock"), grid(
          shiny::numericInput(ns("nv_cost"), "Unit cost c", 10, min = 0),
          shiny::numericInput(ns("nv_price"), "Selling price p", 16, min = 0),
          shiny::numericInput(ns("nv_salvage"), "Salvage value v", 6, min = 0),
          shiny::numericInput(ns("nv_penalty"), "Penalty per lost customer (optional)", 0, min = 0),
          shiny::numericInput(ns("nv_start"), "Starting inventory u", 20, min = 0)),
        shiny::radioButtons(ns("nv_dist"), "Demand distribution", c("Normal" = "normal", "Discrete table" = "discrete"), inline = TRUE),
        show_in("input.nv_dist === 'normal'", grid(
          shiny::numericInput(ns("nv_mean"), "Mean demand", 100, min = 0),
          shiny::numericInput(ns("nv_sd"), "Standard deviation", 20, min = 0))),
        show_in("input.nv_dist === 'discrete'",
          shiny::radioButtons(ns("nv_table_source"), NULL, c("Enter the table" = "table", "Excel or CSV file" = "file"), inline = TRUE),
          show_in("input.nv_table_source === 'file'",
            shiny::div(class = "pp-source-bar pp-flat",
              shiny::selectInput(ns("nv_library_file"), "Demand and probability file", c("No file selected" = ""), selectize = FALSE),
              pp_more("Add another file", shiny::fileInput(ns("nv_file"), NULL, accept = c(".xlsx", ".csv")))),
            shiny::uiOutput(ns("nv_worksheet_ui")),
            shiny::helpText("Use the columns Demand and Probability. Frequencies are converted to probabilities."),
            shiny::uiOutput(ns("nv_weight_ui")),
            shiny::uiOutput(ns("nv_left_out")),
            show_in("output.has_nv_file === 'yes'", pp_edit_ui(ns, "nv_edit", "Inventory Planning"))),
          show_in("input.nv_table_source === 'table'", facility_table_input(ns("nv_table"), "Discrete demand", discrete_example,
            row = "demand value", named = FALSE)))),
      panel(shiny::uiOutput(ns("nv_summary")), shiny::h4("Demand distribution and order target"), pp_chart_ui(ns, "nv_plot", "340px"),
        pp_more("Details of the policy", open = TRUE, shiny::div(class = "pp-narrow", DT::DTOutput(ns("nv_table_out"))), inv_download_ui(ns, "nv")))),
    shiny::uiOutput(ns("guide")))
}

# ---------------------------------------------------------------- input helpers

inv_read_items <- function(path, filename, sheet = NULL, keep_summary = FALSE, first_row = "auto") {
  extension <- tolower(tools::file_ext(filename))
  if (extension == "xlsx") {
    data <- pp_read_excel_table(path, sheet, keep_summary = keep_summary, first_row = first_row)
  } else if (extension == "csv") {
    lines <- tryCatch(pp_csv_lines(path), error = function(e) inv_stop(conditionMessage(e)))
    counts <- vapply(c(";", "\t", ","), function(sep) {
      connection <- textConnection(utils::head(lines, 10L), encoding = "UTF-8")
      on.exit(close(connection))
      fields <- utils::count.fields(connection, sep = sep, quote = '"', comment.char = "")
      fields <- fields[!is.na(fields)]
      if (length(fields) && fields[1] > 1L && all(fields == fields[1])) fields[1] else 0
    }, numeric(1))
    if (all(counts == 0)) inv_stop("The CSV file needs a header row and the same number of columns in every row.")
    # Read every column as text so item codes keep leading zeros.
    data <- tryCatch(pp_read_csv_table(lines, c(";", "\t", ",")[which.max(counts)], na.strings = c("", "NA"),
      strip.white = TRUE, first_row = first_row), error = function(e) inv_stop(conditionMessage(e)))
    data <- pp_csv_summary(data, keep_summary)
  } else inv_stop("Upload an .xlsx or .csv file.")
  if (!ncol(data) || !nrow(data)) inv_stop("The file contains no data rows.")
  if (any(!nzchar(trimws(names(data)))) || anyDuplicated(names(data))) inv_stop("Column names must be non-empty and unique.")
  attr(data, "pp_number_columns") <- names(data)[vapply(data, is.numeric, logical(1))]
  data[] <- lapply(data, function(x) trimws(as.character(x)))
  data
}

inv_parse_numbers <- function(x, label, codes = NULL) {
  text <- trimws(as.character(x))
  values <- suppressWarnings(as.numeric(text))
  bad <- which(is.na(values) & !is.na(text) & nzchar(text))
  if (length(bad)) {
    where <- if (!is.null(codes)) paste0(" (item ", codes[bad[1]], ")") else ""
    inv_stop(label, ": '", text[bad[1]], "' in row ", bad[1], where, " is not a number. Use a decimal point.")
  }
  values
}

inv_item_fields <- c(code = "Item code", demand = "Demand", unit_cost = "Unit cost",
  order_cost = "Ordering / setup cost S", holding = "Holding cost h (per unit per year)",
  production = "Production rate P", lead_time = "Lead time")

inv_header_names <- list(
  code = c("itemcode", "item", "itemno", "itemid", "itemname", "code", "sku", "part", "partno", "partnumber", "product",
    "productcode", "productid", "productname", "name", "kod", "urunkodu", "urun", "urunadi", "stokkodu", "malzemekodu", "malzeme"),
  demand = c("demand", "annualdemand", "usage", "annualusage", "quantity", "qty", "sales", "talep", "yilliktalep", "satis", "miktar"),
  unit_cost = c("unitcost", "cost", "unitprice", "price", "unitvalue", "value", "birimmaliyet", "maliyet", "birimfiyat", "fiyat"),
  order_cost = c("orderingcost", "ordercost", "setupcost", "orderingsetupcost", "costperorder", "costpersetup", "orderingcostperorder",
    "setupcostpersetup", "siparismaliyeti", "siparisvermemaliyeti", "siparisbasinamaliyet", "hazirlikmaliyeti"),
  holding = c("holdingcost", "carryingcost", "stoktutmamaliyeti", "eldebulundurmamaliyeti"),
  production = c("productionrate", "prodrate", "production", "uretimhizi"),
  lead_time = c("leadtime", "lead", "teminsuresi", "tedariksuresi"))

# Columns of a demand distribution, used by the file list and by Newsvendor. Whole names come first and single
# words of names (Demand in units, Order frequency) only when no whole name fits; Discount is not a count. exact: whole names were enough. likely: parts of names fit and there is no period column.
inv_demand_columns <- function(headers) {
  key <- ap_header_key(headers)
  whole <- list(demand = c("demand", "talep"), probability = c("probability", "prob", "olasilik"),
    frequency = c("frequency", "freq", "frekans", "count"))
  parts <- c(demand = "^(demand|talep)", probability = "^(prob|olasilik)", frequency = "^(freq|frekans|counts?$)")
  words <- ap_header_words(headers)
  exact <- lapply(whole, function(names) headers[key %in% names])
  found <- lapply(names(whole), function(field) if (length(exact[[field]])) exact[[field]] else headers[vapply(words, function(word) any(grepl(parts[[field]], word)), logical(1))])
  names(found) <- names(whole)
  # Next to a period column, Count or Customer count is a second series, not a distribution.
  series <- any(key %in% ap_header_key(pp_period_names))
  named <- length(exact$demand) > 0L && length(c(exact$probability, exact$frequency)) > 0L
  complete <- length(found$demand) > 0L && length(c(found$probability, found$frequency)) > 0L
  c(found, exact = named && !(series && !length(exact$probability) && identical(ap_header_key(exact$frequency), "count")),
    likely = complete && !series)
}

# The file column for every field. Whole names come first for all fields, and only then parts of names, so
# Production_rate is never taken as a product code. A part of a name counts only with the word that says what it
# measures: Reorder_point and Order_frequency are not ordering costs, Holding_rate is not a cost per unit. The attribute "unclear" lists fields with several matches.
# S is the cost of placing one order. A backorder or shortage cost, a total or yearly amount, a rate and a cost per
# unit measure something else, so they are never suggested for it.
inv_order_cost_headers <- function(headers) {
  other <- paste("back.*", "short.*", "stockout.*", "stock", "lost", "penalt.*", "late", "delay.*", "total.*", "sum", "annual.*", "year.*", "month.*", "week.*",
    "daily", "day", "hold.*", "carry.*", "unit.*", "rate.*", "percent.*", "point", "frequency", "quantity", "qty", "date", "time",
    "toplam.*", "yillik", "yil", "aylik", "gunluk", "birim.*", "oran.*", "yuzde.*", "gecik.*", "eksik.*", "yoksatma", "kayip", "elde.*", "stok.*", sep = "|")
  joined <- "back.?order|short|total|annual|yearly|toplam|yillik|percent|lost|penalt"
  words <- ap_header_words(headers)
  not_s <- grepl("%", headers, fixed = TRUE) | grepl(joined, ap_header_key(headers)) |
    vapply(words, function(word) any(grepl(sprintf("^(%s)$", other), word)), logical(1))
  order <- vapply(words, function(word) any(grepl("^(order(s|ing)?|setup|siparis.*|hazirlik.*)$", word)) || any(head(word, -1L) == "set" & tail(word, -1L) == "up"), logical(1))
  cost <- vapply(words, function(word) any(grepl("^(costs?|maliyet.*|bedel.*)$", word)), logical(1))
  list(whole = !not_s, part = !not_s & ((order & cost) | ap_header_key(headers) %in% c("setup", "ordering")))
}
inv_guess_columns <- function(headers) {
  key <- ap_header_key(sub(ap_unit_suffix_pattern, "", headers, perl = TRUE))
  parts <- list(code = "^(?!.*(cost|price|demand|rate|maliyet|fiyat|talep)).*(item|code|sku|part|product(?!ion)|name|kod)",
    order_cost = "", # by words, see inv_order_cost_headers()
    holding = "^(?!.*(rate|percent|oran|total|toplam)).*((hold|carry|stoktut|bulundurma).*(cost|maliyet)|cost.*(hold|carry))|^(holding|carrying)$",
    production = "^(?!.*(total|toplam)).*(production(rate|speed|capacity|per|$)|prodrate|uretimhiz)",
    lead_time = "^(?!.*(demand|talep)).*(lead(time|day|week|month)|(temin|tedarik).*sure)",
    demand = "^(?!.*(order|hand|safety|lead|siparis|temin)).*(demand|usage|quantity|qty|sales|talep)",
    unit_cost = "^(?!.*(order|setup|hold|carry|total|siparis|toplam|short|stockout|penalt|lost|annual|yearly|yillik)).*(unitcost|price|cost|value|maliyet|fiyat)")
  guess <- stats::setNames(as.list(rep("", length(parts))), names(parts))
  unclear <- list()
  assign_field <- function(field, hits) {
    hits <- setdiff(hits, unlist(guess))
    if (!length(hits)) return()
    guess[[field]] <<- hits[1L]
    if (length(hits) > 1L) unclear[[field]] <<- hits
  }
  ordering <- inv_order_cost_headers(headers)
  for (field in names(parts)) {
    found <- match(key, inv_header_names[[field]])
    if (field == "order_cost") found[!ordering$whole] <- NA
    assign_field(field, headers[order(found)][seq_len(sum(!is.na(found)))])
  }
  for (field in names(parts)) if (!nzchar(guess[[field]])) assign_field(field,
    headers[if (field == "order_cost") ordering$part else grepl(parts[[field]], key, perl = TRUE)])
  # A column that another field took by its whole name is not a second choice.
  unclear <- Filter(function(hits) length(hits) > 1L, lapply(stats::setNames(names(unclear), names(unclear)), function(field)
    c(guess[[field]], setdiff(unclear[[field]], unlist(guess)))))
  attr(guess, "unclear") <- unclear
  guess
}

inv_items_table <- function(raw, mapping) {
  for (field in c("code", "demand", "unit_cost")) {
    if (!nzchar(mapping[[field]] %||% "")) inv_stop("Select the ", inv_item_fields[[field]], " column of the item list.")
  }
  used <- unlist(mapping[nzchar(unlist(mapping))])
  if (anyDuplicated(used)) inv_stop("Each file column can be used for only one field.")
  codes <- raw[[mapping$code]]
  out <- data.frame(code = codes, stringsAsFactors = FALSE)
  for (field in setdiff(names(inv_item_fields), "code")) {
    column <- mapping[[field]] %||% ""
    out[[field]] <- if (nzchar(column)) inv_parse_numbers(raw[[column]], inv_item_fields[[field]], codes) else NA_real_
  }
  out
}

# An item of the file needs its own demand and unit cost. The boxes on the page fill in only the optional values
# (S, h, production rate, lead time), so an order is never based on another item's demand.
inv_check_item <- function(row) {
  if (is.na(row$code) || !nzchar(row$code)) inv_stop("The item code is empty in the file (row ", rownames(row), "). Enter it under Check or edit data.")
  missing <- Filter(function(field) is.na(row[[field]]), c("demand", "unit_cost"))
  if (length(missing)) inv_stop(paste(inv_item_fields[missing], collapse = " and "), if (length(missing) > 1L) " are" else " is",
    " empty in the file for item ", row$code, ". Enter it under Check or edit data.")
  invisible(row)
}

# Average of the forecast periods and what the user should know about it. EOQ, EPQ and discount assume a constant demand.
inv_forecast_demand <- function(sent) {
  values <- as.numeric(sent$demand)
  n <- length(values)
  demand <- round(mean(values), 4)
  unit <- if (length(sent$calendar) == 1L && sent$calendar %in% c("day", "week", "month", "quarter", "year")) sent$calendar else NA_character_
  # There is no quarter in the unit list, so a quarter becomes four quarters of a year.
  quarter <- identical(unit, "quarter")
  if (quarter) { demand <- round(4 * mean(values), 4); unit <- "year" }
  name <- function(x) format(round(x, 2), big.mark = ",", trim = TRUE)
  changing <- grepl("Holt|Winters|Seasonal|Decomposition", sent$method, ignore.case = TRUE)
  uneven <- diff(range(values)) > 0.01 * max(abs(mean(values)), 1e-9)
  list(demand = demand, unit = unit,
    text = sprintf("%s: %s%s.", sent$method, if (n == 1L) paste("forecast of", sent$period[1L]) else
      sprintf("average of %d periods (%s to %s), %s per period", n, sent$period[1L], sent$period[n], name(mean(values))),
      if (quarter) ", multiplied by 4 for one year" else ""),
    warning = if (uneven) sprintf(paste("The forecasts are not constant: they go from %s to %s. These models assume a constant demand,",
        "so they use the average and can run short in the high periods."), name(min(values)), name(max(values)))
      else if (n == 1L && changing) "This method follows a trend or a season, but only one period was sent. Send a full cycle so that the average is representative."
      else "")
}

`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a

inv_table_numbers <- function(raw, label, columns) {
  table <- facility_read_table(raw, label)
  if (ncol(table) != length(columns)) inv_stop(label, ": use exactly ", length(columns), " columns (", paste(columns, collapse = ", "), ").")
  out <- lapply(seq_along(columns), function(j) table[[j]])
  names(out) <- columns
  as.data.frame(out, stringsAsFactors = FALSE)
}

inv_excel_available <- function() requireNamespace("writexl", quietly = TRUE)

inv_write_download <- function(data, file, format, sheet) {
  if (identical(format, "xlsx")) {
    if (!requireNamespace("writexl", quietly = TRUE)) inv_stop("The writexl package is required for Excel downloads.")
    writexl::write_xlsx(stats::setNames(list(data), sheet), file)
  } else utils::write.csv(data, file, row.names = FALSE, na = "")
}

# Screen tables: numbers shown with up to 4 decimals and no trailing zeros; downloads keep full precision.
# Lists longer than `page` rows are shown in pages so the chart and buttons below them stay in reach.
inv_datatable <- function(data, highlight = NULL, page = 25L) {
  shown <- data
  numbers <- which(vapply(data, is.numeric, logical(1)))
  for (j in numbers) shown[[j]] <- inv_fmt(data[[j]], 4)
  paging <- nrow(data) > page
  table <- DT::datatable(shown, rownames = FALSE, selection = "none", class = "compact stripe",
    options = list(dom = if (paging) "tip" else "t", paging = paging, pageLength = page, ordering = FALSE, scrollX = TRUE,
      columnDefs = list(list(className = "dt-right", targets = unname(numbers) - 1L))))
  if (!is.null(highlight)) table <- DT::formatStyle(table, highlight$column, target = "row",
    fontWeight = DT::styleEqual(highlight$value, "bold"), backgroundColor = DT::styleEqual(highlight$value, "#e8f1f8"))
  table
}

# Pareto chart. Bars use the left axis (each item's own $ volume); the cumulative line and the class limits
# use the right axis (0-100 %). Long lists drop the item labels and show the rank instead.
inv_pareto_plot <- function(result, size = 14) {
  t <- result$table
  n <- nrow(t)
  t$x <- seq_len(n)
  top <- max(t$annual_volume)
  many <- n > 40L
  money <- function(v) format(v, big.mark = ",", scientific = FALSE, trim = TRUE)
  plot <- ggplot2::ggplot(t, ggplot2::aes(x = x)) +
    ggplot2::geom_col(ggplot2::aes(y = annual_volume, fill = class), width = if (many) 1 else 0.75) +
    ggplot2::geom_hline(yintercept = c(result$a_limit, result$b_limit) * top / 100, linetype = "dashed", colour = "grey45") +
    ggplot2::geom_line(ggplot2::aes(y = cumulative_percent * top / 100), colour = "#24384b", linewidth = 0.8)
  if (!many) plot <- plot + ggplot2::geom_point(ggplot2::aes(y = cumulative_percent * top / 100), colour = "#24384b")
  plot <- plot + if (many) {
    ggplot2::scale_x_continuous(name = sprintf("Item rank by annual $ volume (%s items)", money(n)), labels = money)
  } else ggplot2::scale_x_continuous(name = "Items sorted by annual $ volume", breaks = t$x, labels = as.character(t$item))
  plot + ggplot2::scale_y_continuous(name = "Annual $ volume per item (bars)", labels = money,
      sec.axis = ggplot2::sec_axis(~ . / top * 100, name = "Cumulative % of $ volume (line)", breaks = seq(0, 100, 20))) +
    ggplot2::scale_fill_manual(values = c(A = "#2f6690", B = "#81a4cd", C = "#c9d6df"), drop = FALSE) +
    ggplot2::labs(fill = "Class", caption = sprintf("Dashed lines: class limits at %s%% and %s%% on the cumulative axis.",
      inv_fmt(result$a_limit), inv_fmt(result$b_limit))) +
    ggplot2::theme_minimal(base_size = size) + ggplot2::theme(legend.position = "bottom",
      axis.text.x = if (!many && n > 12L) ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5) else ggplot2::element_text())
}

inv_rounding_note <- function(r) {
  if (abs(r$q - r$q_star) < 1e-9 * max(1, r$q_star)) return(sprintf("Q* = %s is already a whole number, so no rounding cost arises.", inv_fmt(r$q_star, 4)))
  sprintf("Rounding Q* = %s up to %s raises the annual relevant cost from %s to %s.", inv_fmt(r$q_star, 4), inv_fmt(r$q),
    inv_fmt(r$optimal_costs[["relevant"]], 4), inv_fmt(r$costs[["relevant"]], 4))
}

inv_policy_row <- function(measure, value, unit = "") data.frame(Measure = measure, Value = value, Unit = unit, stringsAsFactors = FALSE)

# ---------------------------------------------------------------- server

inventory_server <- function(id, library = NULL, forecast_offer = NULL, reset = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    failed <- function(x) inherits(x, "error")
    available <- function(x) {
      shiny::req(!failed(x))
      x
    }
    report <- function(result, sentence, notes = NULL) {
      if (failed(result)) {
        # A wrong item value is already reported beside its box.
        item <- if (isTRUE(input$method %in% c("eoq", "epq", "discount"))) single()
        if (failed(item) && identical(conditionMessage(item), conditionMessage(result))) return(shiny::p(class = "help-block", "The result appears here when the item values above are complete."))
        return(shiny::div(class = "alert alert-warning", role = "alert", conditionMessage(result)))
      }
      shiny::tagList(shiny::div(class = "pp-answer-main pp-lead", sentence),
        lapply(notes, function(note) shiny::p(class = "help-block", note)))
    }
    fmt <- function(x, digits = 4) inv_fmt(x, digits)
    source_file <- pp_source_server(input, session, library, "inventory", empty = "Enter values manually")
    nv_source <- pp_source_server(input, session, library, "newsvendor", upload = "nv_file", select = "nv_library_file")
    W <- shiny::reactive(input$working_days)
    display_unit <- shiny::reactive(input$display_unit)
    time_text <- function(years) {
      value <- tryCatch(inv_years_to_unit(years, display_unit(), W()), error = function(e) NA_real_)
      paste(fmt(value, 2), inv_unit_name(display_unit(), plural = !isTRUE(all.equal(value, 1))))
    }

    # ---- demand sent from Forecasting: the average of the sent periods fills the Demand box
    forecast <- shiny::reactiveVal(NULL)
    pp_on_reset(reset, function() forecast(NULL))
    if (is.function(forecast_offer)) shiny::observeEvent(forecast_offer(), {
      sent <- inv_forecast_demand(forecast_offer())
      forecast(sent)
      shiny::updateRadioButtons(session, "item_source", selected = "manual")
      shiny::updateNumericInput(session, "demand", value = sent$demand)
      # Without dates the length of a period is unknown. No result is shown until the user chooses it.
      if (is.na(sent$unit)) shiny::updateSelectInput(session, "demand_unit", choices = c("Choose..." = "none", inv_time_units), selected = "none")
      else shiny::updateSelectInput(session, "demand_unit", selected = sent$unit)
      if (!isTRUE(input$method %in% c("eoq", "epq", "discount"))) shiny::updateTabsetPanel(session, "method", selected = "eoq")
    })
    output$forecast_note <- shiny::renderUI({
      if (!is.function(forecast_offer) || !identical(input$item_source, "manual")) return(NULL)
      sent <- forecast()
      if (is.null(sent)) return(shiny::p(class = "help-block", "Demand can also come from Forecasting. Run a forecast there and choose Send to Inventory Planning.", pp_extra_mark()))
      if (!isTRUE(all.equal(input$demand, sent$demand))) return(NULL)
      shiny::tagList(shiny::div(class = "pp-gap", sent$text, pp_extra_mark()),
        if (nzchar(sent$warning)) shiny::div(class = "alert alert-warning", sent$warning))
    })

    # ---- uploaded item list
    worksheet <- pp_sheet_server(input, session, source_file, "inventory", "worksheet")
    output$worksheet_ui <- shiny::renderUI(worksheet$ui())
    file_items <- shiny::reactive({
      shiny::req(source_file())
      tryCatch({
        if (tolower(tools::file_ext(source_file()$name)) == "xlsx" && !length(worksheet$sheets())) inv_stop("The Excel worksheets could not be read.")
        inv_read_items(source_file()$datapath, source_file()$name, worksheet$sheet(), keep_summary(), first_row())
      }, error = identity)
    })
    keep_summary <- pp_left_out_server(input, output, session,
      shiny::reactive(paste(c(source_file()$datapath, worksheet$sheet()), collapse = "|")), function() file_items())
    first_row <- attr(keep_summary, "first_row")
    raw_items <- pp_edit_server(input, output, session, "edit", file_items,
      shiny::reactive(paste(c(source_file()$datapath, worksheet$sheet(), keep_summary(), first_row(), "none"), collapse = "|")), reset)
    shiny::observeEvent(source_file(), {
      shiny::updateRadioButtons(session, "abc_source", selected = "file")
      shiny::updateRadioButtons(session, "item_source", selected = "file")
    })
    output$mapping_ui <- shiny::renderUI({
      raw <- file_items()
      if (failed(raw)) return(NULL)
      guess <- inv_guess_columns(names(raw))
      choices <- c("(not in file)" = "", names(raw))
      shiny::div(class = "pp-grid",
        lapply(names(inv_item_fields), function(field) {
          label <- inv_item_fields[[field]]
          if (field %in% c("code", "demand", "unit_cost")) label <- paste(label, "(required)")
          shiny::selectInput(ns(paste0("col_", field)), label, choices, selected = guess[[field]])
        }))
    })
    mapping <- shiny::reactive(stats::setNames(lapply(names(inv_item_fields), function(field)
      input[[paste0("col_", field)]] %||% ""), names(inv_item_fields)))
    items <- shiny::reactive({
      raw <- raw_items()
      if (failed(raw)) return(raw)
      tryCatch(inv_items_table(raw, mapping()), error = identity)
    })
    output$has_items <- shiny::renderText(if (is.null(source_file()) || failed(file_items())) "no" else "yes")
    shiny::outputOptions(output, "has_items", suspendWhenHidden = FALSE)
    # The column boxes give the mapping, so they are kept even while they are folded away.
    shiny::outputOptions(output, "mapping_ui", suspendWhenHidden = FALSE)
    output$file_status <- shiny::renderUI({
      if (is.null(source_file())) return(NULL)
      data <- items()
      if (failed(data)) return(shiny::div(class = "alert alert-warning", conditionMessage(data)))
      guess <- inv_guess_columns(names(file_items()))
      unclear <- attr(guess, "unclear")
      # Only while the suggested column is in use: another choice answers the question.
      unclear <- unclear[vapply(names(unclear), function(field) identical(mapping()[[field]], guess[[field]]), logical(1))]
      shiny::tagList(lapply(names(unclear), function(field) shiny::div(class = "alert alert-warning", sprintf(
          "%s can come from the columns %s. %s is used. Change it under Which columns should the app read? if this is wrong.",
          inv_item_fields[[field]], paste(unclear[[field]], collapse = ", "), guess[[field]]))),
        # Excel can show the number 7 as 007. The zeros are not in the cell, so they are not guessed.
        if (mapping()$code %in% attr(file_items(), "pp_number_columns")) shiny::p(class = "help-block", sprintf(
          "The item codes are numbers in the workbook and are read as %s. If Excel shows them with leading zeros (007), store the codes as text in Excel.",
          paste(utils::head(data$code, 3L), collapse = ", "))),
        shiny::div(class = "pp-chips", shiny::span(class = "pp-chip", source_file()$name),
        shiny::span(class = "pp-chip", sprintf("%d item%s", nrow(data), if (nrow(data) == 1L) "" else "s"))))
    })
    output$template <- shiny::downloadHandler(filename = "inventory-items-template.csv", content = function(file) {
      utils::write.csv(data.frame(Item_code = c("X", "Y", "Z"), Demand = c(8, 3, 5), Unit_cost = c(10, 5, 1),
        Ordering_cost = c(10, 10, 10), Holding_cost = c(2, 1, 0.2), Production_rate = c(NA, NA, NA),
        Lead_time = c(5, 5, 5)), file, row.names = FALSE, na = "")
    })
    output$item_picker <- shiny::renderUI({
      data <- items()
      if (is.null(source_file())) return(shiny::helpText("Choose a file with an item list under Data source."))
      if (failed(data)) return(NULL)
      shiny::selectInput(ns("item"), "Item", stats::setNames(seq_len(nrow(data)),
        ifelse(is.na(data$code) | !nzchar(data$code), sprintf("(no code, row %d)", seq_len(nrow(data))), data$code)))
    })

    # ---- single-item inputs (manual or from the selected file row)
    item_row <- shiny::reactive(tryCatch({
      if (!identical(input$item_source, "file")) NULL else {
        if (is.null(source_file())) inv_stop("Choose a file with an item list, or choose Enter values.")
        data <- items()
        if (failed(data)) stop(data)
        index <- suppressWarnings(as.integer(input$item))
        if (!length(index) || is.na(index) || index < 1L || index > nrow(data)) inv_stop("Select an item from the uploaded list.")
        data[index, , drop = FALSE]
      }
    }, error = identity))
    single <- shiny::reactive(tryCatch({
      units <- list(demand = input$demand_unit, lead = input$lead_unit)
      if (identical(units$demand, "none")) inv_stop("How long is one forecast period? Choose it under Time units, Demand is given per.")
      row <- item_row()
      if (failed(row)) stop(row)
      if (!is.null(row)) inv_check_item(row)
      pick <- function(field, manual) {
        if (!is.null(row) && !is.na(row[[field]])) list(value = row[[field]], source = "File") else list(value = manual, source = "Manual")
      }
      demand <- pick("demand", input$demand)
      cost <- pick("unit_cost", input$unit_cost)
      order <- pick("order_cost", input$order_cost)
      lead <- pick("lead_time", input$lead_time)
      file_h <- pick("holding", NA)
      label <- if (is.null(row)) "Manual item" else row$code
      d_value <- inv_value(demand$value, "Demand", positive = TRUE)
      unit_cost <- inv_value(cost$value, "Unit cost c")
      hold <- if (identical(file_h$source, "File")) inv_holding("direct", file_h$value)
              else inv_holding(input$holding_mode, input$holding, input$holding_rate, unit_cost)
      lead_value <- inv_value(lead$value, "Lead time")
      D <- inv_rate_per_year(d_value, units$demand, W())
      L <- inv_duration_years(lead_value, units$lead, W())
      used <- rbind(
        data.frame(Parameter = "Demand (lambda)", Entered = fmt(d_value), Unit = paste("units per", inv_unit_name(units$demand, FALSE)),
          `Per year` = fmt(D), Source = demand$source, check.names = FALSE),
        data.frame(Parameter = "Unit cost c", Entered = fmt(unit_cost), Unit = "per unit", `Per year` = "", Source = cost$source, check.names = FALSE),
        data.frame(Parameter = "Ordering / setup cost S", Entered = fmt(order$value), Unit = "per order", `Per year` = "", Source = order$source, check.names = FALSE),
        data.frame(Parameter = "Holding cost h", Entered = if (hold$mode == "rate") paste0(fmt(input$holding_rate), "% x c") else fmt(hold$h),
          Unit = "per unit per year", `Per year` = fmt(hold$h), Source = file_h$source, check.names = FALSE),
        data.frame(Parameter = "Lead time (tau)", Entered = fmt(lead_value), Unit = inv_unit_name(units$lead), `Per year` = paste(fmt(L), "years"),
          Source = lead$source, check.names = FALSE))
      list(label = label, row = row, D = D, unit_cost = unit_cost, S = order$value, h = hold$h, hold = hold,
           L = L, lead_value = lead_value, units = units, used = used)
    }, error = identity))

    output$supplied <- shiny::renderText({
      row <- item_row()
      if (is.null(row) || failed(row)) return("")
      # Demand and unit cost always come from the file, also while they are missing there.
      fields <- setdiff(names(inv_item_fields), "code")
      paste0("|", paste(fields[fields %in% c("demand", "unit_cost") | !vapply(fields, function(field) is.na(row[[field]]), logical(1))], collapse = "|"), "|")
    })
    shiny::outputOptions(output, "supplied", suspendWhenHidden = FALSE)
    output$inputs_status <- shiny::renderUI({
      s <- single()
      if (failed(s)) shiny::div(class = "alert alert-warning", conditionMessage(s))
    })
    output$inputs_used <- shiny::renderUI({
      used <- available(single())$used
      rows <- lapply(seq_len(nrow(used)), function(i) shiny::tags$tr(
        shiny::tags$td(used$Parameter[i]),
        shiny::tags$td(paste(used$Entered[i], used$Unit[i]), if (nzchar(used[["Per year"]][i]) && used[["Per year"]][i] != used$Entered[i])
          shiny::tags$div(class = "text-muted", paste("=", used[["Per year"]][i],
            if (grepl("years", used[["Per year"]][i])) "" else if (used$Unit[i] == "per unit per year") "per unit per year" else "per year"))),
        shiny::tags$td(used$Source[i])))
      shiny::tags$table(class = "table table-condensed", style = "font-size: 12.5px;",
        shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Input"), shiny::tags$th("Value"), shiny::tags$th("Source"))),
        shiny::tags$tbody(rows))
    })

    # ---- ABC
    abc <- shiny::reactive(tryCatch({
      if (identical(input$abc_source, "file")) {
        if (is.null(source_file())) inv_stop("Choose a file with an item list under Data source, or use the table.")
        data <- items()
        if (failed(data)) stop(data)
        codes <- data$code; demand <- data$demand; cost <- data$unit_cost
      } else {
        table <- inv_table_numbers(input$abc_table, "Items", c("code", "demand", "unit_cost"))
        codes <- table$code
        demand <- inv_parse_numbers(table$demand, "Demand", codes)
        cost <- inv_parse_numbers(table$unit_cost, "Unit cost", codes)
      }
      annual <- inv_rate_per_year(demand, input$demand_unit, W())
      result <- inv_abc(codes, annual, cost, input$a_limit, input$b_limit)
      result$source <- if (identical(input$abc_source, "file")) source_file()$name else "table"
      result
    }, error = identity))
    abc_table <- shiny::reactive({
      t <- available(abc())$table
      data.frame(Rank = t$rank, Item = t$item, `Annual demand` = t$annual_demand, `Unit cost` = t$unit_cost,
        `Annual $ volume` = t$annual_volume, `Share (%)` = round(t$share_percent, 4),
        `Cumulative (%)` = round(t$cumulative_percent, 4), Class = t$class, check.names = FALSE)
    })
    output$abc_summary <- shiny::renderUI({
      result <- abc()
      count <- function(n) sprintf("%d item%s", n, if (n == 1) "" else "s")
      notes <- if (!failed(result)) c(sprintf("Class A: %s, %s%% of the $ volume. Class B: %s, %s%%. Class C: %s, %s%%. Total annual $ volume %s.",
        count(result$class_counts[1]), fmt(result$class_shares[1], 2), count(result$class_counts[2]), fmt(result$class_shares[2], 2),
        count(result$class_counts[3]), fmt(result$class_shares[3], 2), fmt(result$total_volume, 2)),
        if (input$demand_unit != "year") sprintf("Demand per %s was converted to annual demand.", inv_unit_name(input$demand_unit, FALSE)),
        result$warnings)
      report(result, if (!failed(result)) result$summary, notes)
    })
    output$abc_result <- DT::renderDT({
      table <- inv_datatable(abc_table())
      DT::formatStyle(table, "Class", target = "row", backgroundColor = DT::styleEqual(c("A", "B", "C"), c("#e8f1f8", "#f5f5f5", "#ffffff")))
    }, server = FALSE)
    pp_chart_server(input, output, session, "abc_plot", "Pareto chart", function(size) inv_pareto_plot(available(abc()), size), function(x, panel) {
      table <- available(abc())$table
      i <- min(max(1L, round(x)), nrow(table))
      list(x = i, lines = c(Item = as.character(table$item[i]), Class = as.character(table$class[i]),
        "Annual $ volume" = fmt(table$annual_volume[i], 2), "Cumulative share" = paste0(fmt(table$cumulative_percent[i], 2), "%")))
    })

    # ---- EOQ
    eoq <- shiny::reactive(tryCatch({
      s <- single()
      if (failed(s)) stop(s)
      result <- inv_eoq(s$D, s$S, s$h, s$unit_cost, s$L)
      result$item <- s$label
      result
    }, error = identity))
    eoq_sentence <- function(r) {
      if (r$lead_time_years == 0) {
        return(sprintf("Order %s units when the stock runs out (zero lead time); this happens about every %s.", fmt(r$q), time_text(r$cycle_years)))
      }
      sprintf("Order %s units when the inventory position falls to %s %s; this happens about every %s.",
        fmt(r$q), fmt(r$r), if (r$r == 1) "unit" else "units", time_text(r$cycle_years))
    }
    eoq_policy <- shiny::reactive({
      r <- available(eoq())
      d <- display_unit()
      rbind(
        inv_policy_row("Economic order quantity Q* (unrounded)", r$q_star, "units"),
        inv_policy_row("Order quantity Q (rounded up)", r$q, "units"),
        inv_policy_row("Orders per year (average)", r$orders_per_year, "orders"),
        inv_policy_row("Time between orders", inv_years_to_unit(r$cycle_years, d, W()), inv_unit_name(d)),
        inv_policy_row("Lead time", inv_years_to_unit(r$lead_time_years, d, W()), inv_unit_name(d)),
        inv_policy_row("Reorder point lambda x tau (unrounded)", r$r_raw, "units"),
        inv_policy_row("Reorder point R (rounded up, inventory position)", r$r, "units"),
        inv_policy_row("Orders already on the way when reordering", r$on_order, "orders"),
        inv_policy_row("On-hand stock when reordering", r$on_hand_trigger, "units"),
        inv_policy_row("Safety stock (deterministic demand)", 0, "units"),
        inv_policy_row("Annual ordering cost", r$costs[["ordering"]], "per year"),
        inv_policy_row("Annual holding cost", r$costs[["holding"]], "per year"),
        inv_policy_row("Annual relevant cost (rounded Q)", r$costs[["relevant"]], "per year"),
        inv_policy_row("Annual relevant cost at unrounded Q*", r$optimal_costs[["relevant"]], "per year"),
        inv_policy_row("Annual purchase cost", r$costs[["purchase"]], "per year"),
        inv_policy_row("Total annual cost including purchases", r$costs[["total"]], "per year"))
    })
    output$eoq_summary <- shiny::renderUI({
      r <- eoq()
      notes <- if (!failed(r)) c(
        if (r$on_order > 0) sprintf(paste("The lead time (%s) is longer than the time between orders (%s): %s earlier order%s %s still on the way when a new order is placed,",
          "so the on-hand stock at that moment is %s units. Compare R with the inventory position (on hand + on order), not with the stock on the shelf."),
          time_text(r$lead_time_years), time_text(r$cycle_years), fmt(r$on_order), if (r$on_order > 1) "s" else "", if (r$on_order > 1) "are" else "is", fmt(r$on_hand_trigger)),
        inv_rounding_note(r))
      report(r, if (!failed(r)) eoq_sentence(r), notes)
    })
    output$eoq_table <- DT::renderDT(inv_datatable(eoq_policy()), server = FALSE)
    pp_chart_server(input, output, session, "eoq_plot", "Inventory level over time", function(size) {
      r <- available(eoq())
      path <- inv_eoq_path(r)
      path$time <- inv_years_to_unit(path$time, display_unit(), W())
      ggplot2::ggplot(path, ggplot2::aes(time, level, colour = series, linetype = series)) +
        ggplot2::geom_line(linewidth = 0.9) +
        ggplot2::geom_hline(yintercept = r$r, colour = "#b5651d", linetype = "dotted") +
        ggplot2::annotate("text", x = 0, y = r$r, label = paste("R =", fmt(r$r)), vjust = -0.5, hjust = 0, colour = "#b5651d") +
        ggplot2::scale_colour_manual(values = c("On-hand stock" = "#2f6690", "Inventory position (on hand + on order)" = "#b5651d")) +
        ggplot2::scale_linetype_manual(values = c("On-hand stock" = "solid", "Inventory position (on hand + on order)" = "dashed")) +
        ggplot2::labs(x = sprintf("Time (%s)", inv_unit_name(display_unit())), y = "Units", colour = NULL, linetype = NULL) +
        ggplot2::expand_limits(y = 0) + ggplot2::theme_minimal(base_size = size) + ggplot2::theme(legend.position = "bottom")
    }, function(x, panel) {
      path <- inv_eoq_path(available(eoq()))
      path$time <- inv_years_to_unit(path$time, display_unit(), W())
      x <- min(max(0, x), max(path$time))
      level <- lapply(split(path, path$series), function(line) fmt(stats::approx(line$time, line$level, x, ties = "ordered", rule = 2)$y, 1))
      list(x = x, lines = c(stats::setNames(fmt(x, 2), sprintf("Time (%s)", inv_unit_name(display_unit()))), unlist(level)))
    })

    # Policy table for every item in the uploaded list.
    eoq_all <- shiny::reactive({
      data <- items()
      shiny::req(!is.null(source_file()), !failed(data))
      columns <- c("Annual demand", "Unit cost", "S", "h", "Q*", "Q", "Orders per year", "Time between orders", "R",
        "Orders on the way", "On-hand at reorder", "Annual relevant cost")
      values <- matrix(NA_real_, nrow(data), length(columns), dimnames = list(NULL, columns))
      status <- rep("OK", nrow(data))
      for (i in seq_len(nrow(data))) {
        outcome <- tryCatch({
          inv_check_item(data[i, , drop = FALSE])
          demand <- inv_rate_per_year(data$demand[i], input$demand_unit, W())
          S <- if (!is.na(data$order_cost[i])) data$order_cost[i] else input$order_cost
          h <- if (!is.na(data$holding[i])) data$holding[i] else inv_holding(input$holding_mode, input$holding, input$holding_rate, data$unit_cost[i])$h
          lead <- inv_duration_years(if (!is.na(data$lead_time[i])) data$lead_time[i] else input$lead_time, input$lead_unit, W())
          r <- inv_eoq(demand, S, h, data$unit_cost[i], lead)
          row <- c(r$demand, data$unit_cost[i], S, h, r$q_star, r$q, r$orders_per_year,
            inv_years_to_unit(r$cycle_years, display_unit(), W()), r$r, r$on_order, r$on_hand_trigger, r$costs[["relevant"]])
          if (length(row) != length(columns)) inv_stop("A value needed for this item is missing; check the values entered above.")
          row
        }, error = function(e) conditionMessage(e))
        if (is.character(outcome)) {
          status[i] <- outcome
          values[i, "Unit cost"] <- data$unit_cost[i]
        } else values[i, ] <- outcome
      }
      data.frame(Item = data$code, values, Status = status, check.names = FALSE, stringsAsFactors = FALSE)
    })
    output$eoq_all_ui <- shiny::renderUI({
      data <- items()
      if (is.null(source_file()) || failed(data)) return(NULL)
      shiny::tagList(shiny::h4("Policy table for all items in the uploaded list"),
        shiny::helpText(sprintf("Missing S, h or lead time values use the values entered above. Time between orders is in %s.", inv_unit_name(display_unit()))),
        shiny::uiOutput(ns("eoq_all_problems")),
        DT::DTOutput(ns("eoq_all_table")), shiny::div(style = "margin-top: 6px;",
          shiny::downloadButton(ns("eoq_all_csv"), "Download CSV"),
          if (inv_excel_available()) shiny::downloadButton(ns("eoq_all_xlsx"), "Download Excel")))
    })
    # Kept apart from eoq_all_ui so an input change refreshes the count without rebuilding the table container.
    output$eoq_all_problems <- shiny::renderUI({
      policy <- eoq_all()
      problems <- sum(policy$Status != "OK")
      if (problems) shiny::div(class = "alert alert-warning", sprintf("%d of %d items have no policy; the Status column gives the reason for each.",
        problems, nrow(policy)))
    })
    output$eoq_all_table <- DT::renderDT(inv_datatable(eoq_all()), server = FALSE)
    output$eoq_all_csv <- shiny::downloadHandler(filename = function() "inventory-policy-all-items.csv",
      content = function(file) inv_write_download(eoq_all(), file, "csv", "Policy"))
    output$eoq_all_xlsx <- shiny::downloadHandler(filename = function() "inventory-policy-all-items.xlsx",
      content = function(file) inv_write_download(eoq_all(), file, "xlsx", "Policy"))

    # ---- EPQ
    epq <- shiny::reactive(tryCatch({
      s <- single()
      if (failed(s)) stop(s)
      p_file <- if (!is.null(s$row)) s$row$production else NA
      p_value <- if (!is.na(p_file)) p_file else input$production
      P <- inv_rate_per_year(inv_value(p_value, "Production rate P", positive = TRUE), input$production_unit, W())
      result <- inv_epq(s$D, P, s$S, s$h, s$unit_cost)
      result$item <- s$label
      result
    }, error = identity))
    epq_policy <- shiny::reactive({
      r <- available(epq())
      d <- display_unit()
      rbind(
        inv_policy_row("Production rate P", r$production, "units per year"),
        inv_policy_row("Demand rate lambda", r$demand, "units per year"),
        inv_policy_row("Lot size Q* (unrounded)", r$q_star, "units"),
        inv_policy_row("Lot size Q (rounded up)", r$q, "units"),
        inv_policy_row("Production runs per year (average)", r$runs_per_year, "runs"),
        inv_policy_row("Uptime (production) per run", inv_years_to_unit(r$uptime_years, d, W()), inv_unit_name(d)),
        inv_policy_row("Downtime per run", inv_years_to_unit(r$downtime_years, d, W()), inv_unit_name(d)),
        inv_policy_row("Cycle time", inv_years_to_unit(r$cycle_years, d, W()), inv_unit_name(d)),
        inv_policy_row("Maximum inventory Q(1 - lambda/P)", r$max_inventory, "units"),
        inv_policy_row("Annual setup cost", r$costs[["setup"]], "per year"),
        inv_policy_row("Annual holding cost", r$costs[["holding"]], "per year"),
        inv_policy_row("Annual relevant cost (rounded Q)", r$costs[["relevant"]], "per year"),
        inv_policy_row("Annual relevant cost at unrounded Q*", r$optimal_costs[["relevant"]], "per year"),
        inv_policy_row("Annual production cost (c x lambda)", r$costs[["purchase"]], "per year"),
        inv_policy_row("Total annual cost including production", r$costs[["total"]], "per year"))
    })
    output$epq_summary <- shiny::renderUI({
      r <- epq()
      sentence <- if (!failed(r)) sprintf("Produce %s units per run and start the next run when the stock reaches zero; each run lasts %s and repeats about every %s.",
        fmt(r$q), time_text(r$uptime_years), time_text(r$cycle_years))
      notes <- if (!failed(r)) c(sprintf("Stock rises at P - lambda = %s units per year while producing and peaks at %s units.",
        fmt(r$production - r$demand), fmt(r$max_inventory)), inv_rounding_note(r))
      report(r, sentence, notes)
    })
    output$epq_table <- DT::renderDT(inv_datatable(epq_policy()), server = FALSE)
    pp_chart_server(input, output, session, "epq_plot", "Inventory level over time", function(size) {
      r <- available(epq())
      path <- inv_epq_path(r)
      path$time <- inv_years_to_unit(path$time, display_unit(), W())
      ggplot2::ggplot(path, ggplot2::aes(time, level)) + ggplot2::geom_line(colour = "#2f6690", linewidth = 0.9) +
        ggplot2::geom_hline(yintercept = r$max_inventory, linetype = "dotted", colour = "grey40") +
        ggplot2::annotate("text", x = 0, y = r$max_inventory, label = paste("Maximum inventory", fmt(r$max_inventory)), vjust = -0.5, hjust = 0) +
        ggplot2::labs(x = sprintf("Time (%s)", inv_unit_name(display_unit())), y = "On-hand units") +
        ggplot2::expand_limits(y = 0) + ggplot2::theme_minimal(base_size = size)
    }, function(x, panel) {
      path <- inv_epq_path(available(epq()))
      path$time <- inv_years_to_unit(path$time, display_unit(), W())
      x <- min(max(0, x), max(path$time))
      list(x = x, lines = c(stats::setNames(fmt(x, 2), sprintf("Time (%s)", inv_unit_name(display_unit()))),
        "On-hand units" = fmt(stats::approx(path$time, path$level, x, ties = "ordered", rule = 2)$y, 1)))
    })

    # ---- All-units quantity discount
    discount <- shiny::reactive(tryCatch({
      s <- single()
      if (failed(s)) stop(s)
      breaks <- inv_table_numbers(input$breaks, "Price breaks", c("min_qty", "unit_price"))
      mode <- if (s$hold$mode == "direct") "direct" else "rate"
      result <- inv_discount(s$D, s$S, breaks, mode, s$h, input$holding_rate)
      result$item <- s$label
      result
    }, error = identity))
    discount_table <- shiny::reactive({
      t <- available(discount())$table
      data.frame(Row = t$row, `From quantity` = t$min_qty, `To quantity` = t$max_qty, `Unit price` = t$unit_price,
        h = t$holding, EOQ = t$eoq, Realizable = ifelse(t$realizable, "Yes", "No"), Candidate = t$candidate,
        `Purchase cost` = t$purchase, `Ordering cost` = t$ordering, `Holding cost` = t$holding_cost,
        `Total annual cost` = t$total, Selected = ifelse(t$best, "Lowest rounded-up", ""), check.names = FALSE)
    })
    output$discount_summary <- shiny::renderUI({
      r <- discount()
      sentence <- if (!failed(r)) sprintf("Order %s units at %s per unit; the total annual cost including purchases is %s%s.",
        fmt(r$q), fmt(r$price), fmt(r$total, 2), if (nrow(r$table) > 1L) sprintf(", the lowest among the rounded-up candidates of the %d price ranges", nrow(r$table)) else "")
      s <- single()
      notes <- if (!failed(r)) c(
        if (!failed(s)) sprintf("Prices come from the table, so the unit cost c of the item (%s) is not used on this tab.%s", fmt(s$unit_cost),
          if (!any(abs(r$table$unit_price - s$unit_cost) <= 1e-9 * max(1, abs(s$unit_cost))))
            sprintf(" It differs from every price in the table: check that the price breaks belong to %s.",
              if (is.null(s$row)) "this item" else paste("item", s$label)) else ""),
        "A candidate below its range is raised to the range's first quantity; an EOQ above its range is capped at the range's last quantity and is never priced at the lower price.",
        if (r$whole_saving > 0) sprintf(paste("The EOQ is rounded up, as in the course. Among all whole quantities,",
          "%s at %s per unit would cost %s, which is %s less per year."), paste(fmt(r$whole_q), if (r$whole_q == 1) "unit" else "units"), fmt(r$whole_price), fmt(r$whole_total, 2), if (r$whole_saving >= 0.01) fmt(r$whole_saving, 2) else format(r$whole_saving, digits = 2)),
        if (r$tie) "Several candidates have the same lowest cost; the smaller order quantity is selected.")
      report(r, sentence, notes)
    })
    output$discount_table <- DT::renderDT(inv_datatable(discount_table(), list(column = "Selected", value = "Lowest rounded-up")), server = FALSE)
    pp_chart_server(input, output, session, "discount_plot", "Annual cost curves", function(size) {
      r <- available(discount())
      curves <- inv_discount_curves(r)
      t <- r$table
      points <- data.frame(q = t$candidate, total = t$total, price = sprintf("%s per unit", inv_fmt(t$unit_price)), best = t$best)
      # Legend in price-break order (10, 9.9, 9.8), not in alphabetical order.
      prices <- unique(points$price)
      curves$price <- factor(curves$price, levels = prices)
      points$price <- factor(points$price, levels = prices)
      valid <- curves
      valid$total[!valid$valid] <- NA
      ggplot2::ggplot(curves, ggplot2::aes(q, total, colour = price)) +
        ggplot2::geom_line(linetype = "dashed", alpha = 0.5) +
        ggplot2::geom_line(data = valid, linewidth = 1.2, na.rm = TRUE) +
        ggplot2::geom_point(data = points, size = 2.5) +
        ggplot2::geom_point(data = points[points$best, ], size = 5, shape = 21, colour = "black", stroke = 1.2) +
        ggplot2::labs(x = "Order quantity Q (units)", y = "Total annual cost\nincluding purchases", colour = "Price",
          caption = "Solid: quantities where the price applies. Dashed: the same cost formula outside the range.\nCircled: selected order quantity.") +
        ggplot2::coord_cartesian(xlim = c(min(t$eoq) * 0.3, max(curves$q)),
          ylim = c(min(curves$total[curves$q >= min(t$eoq) * 0.3]), max(t$total) + 0.5 * (max(t$total) - min(t$total)) + 1)) +
        ggplot2::theme_minimal(base_size = size) + ggplot2::theme(legend.position = "bottom")
    }, function(x, panel) {
      curves <- inv_discount_curves(available(discount()))
      x <- max(min(curves$q), min(round(x), max(curves$q)))
      cost <- lapply(split(curves, factor(curves$price, levels = unique(curves$price))), function(line) paste0(
        fmt(stats::approx(line$q, line$total, x, rule = 2)$y, 2), if (!line$valid[which.min(abs(line$q - x))]) " (price not valid here)"))
      list(x = x, lines = c("Order quantity" = fmt(x), unlist(cost)))
    })
    discount_policy <- shiny::reactive({
      r <- available(discount())
      rbind(inv_policy_row("Selected order quantity (lowest cost among the rounded-up candidates)", r$q, "units"),
        inv_policy_row("Unit price at that quantity", r$price, "per unit"),
        inv_policy_row("Total annual cost including purchases", r$total, "per year"),
        inv_policy_row("Orders per year (average)", r$demand / r$q, "orders"),
        inv_policy_row("Time between orders", inv_years_to_unit(r$q / r$demand, display_unit(), W()), inv_unit_name(display_unit())),
        inv_policy_row("Comparison: cheapest whole quantity", r$whole_q, "units"),
        inv_policy_row("Comparison: total annual cost at that quantity", r$whole_total, "per year"))
    })

    # ---- Newsvendor
    nv_file_data <- shiny::reactive({
      if (is.null(nv_source())) return(NULL)
      tryCatch(inv_read_items(nv_source()$datapath, nv_source()$name, nv_worksheet$sheet(), nv_keep_summary(), nv_first_row()), error = identity)
    })
    nv_worksheet <- pp_sheet_server(input, session, nv_source, "newsvendor", "nv_worksheet")
    output$nv_worksheet_ui <- shiny::renderUI(nv_worksheet$ui())
    nv_keep_summary <- pp_left_out_server(input, output, session, shiny::reactive(paste(c(nv_source()$datapath, nv_worksheet$sheet()), collapse = "|")),
      function() nv_file_data(), id = "nv_left_out")
    nv_first_row <- attr(nv_keep_summary, "first_row")
    nv_raw <- pp_edit_server(input, output, session, "nv_edit", nv_file_data,
      shiny::reactive(paste(c(nv_source()$datapath, nv_worksheet$sheet(), nv_keep_summary(), nv_first_row(), "none"), collapse = "|")), reset)
    output$has_nv_file <- shiny::renderText(if (is.data.frame(nv_file_data())) "yes" else "no")
    shiny::outputOptions(output, "has_nv_file", suspendWhenHidden = FALSE)
    # A file with both probabilities and frequencies. The user chooses one when the two distributions differ or lead to
    # different targets at the current costs, see inv_same_distribution(). The choice carries the file, the worksheet
    # and the data, so it is not used for another file or after an edit.
    nv_weights <- shiny::reactive({
      none <- list(conflict = FALSE, chosen = character())
      raw <- nv_raw()
      if (!is.data.frame(raw)) return(none)
      columns <- inv_demand_columns(names(raw))
      if (length(columns$probability) != 1L || length(columns$frequency) != 1L) return(none)
      if (length(columns$demand) != 1L) return(none)
      ratio <- tryCatch(inv_newsvendor(input$nv_cost, input$nv_price, input$nv_salvage, if (length(input$nv_penalty) && !is.na(input$nv_penalty)) input$nv_penalty else 0,
        0, list(type = "normal", mean = 1, sd = 0))$critical_ratio, error = function(e) NULL)
      same <- inv_same_distribution(raw[[columns$demand]], raw[[columns$probability]], raw[[columns$frequency]], ratio)
      if (is.na(same) || same) return(none)
      key <- paste(c(nv_source()$datapath, nv_worksheet$sheet(), rlang::hash(unname(as.list(raw[unlist(columns[1:3])])))), collapse = "|")
      choices <- stats::setNames(paste0(c("probability", "frequency"), "|", key), c(columns$probability, columns$frequency))
      list(conflict = TRUE, choices = choices, chosen = sub("[|].*", "", intersect(input$nv_weight, choices)))
    })
    output$nv_weight_ui <- shiny::renderUI({
      weights <- nv_weights()
      if (weights$conflict) shiny::radioButtons(ns("nv_weight"), "The two columns give different distributions. Which one should be used?",
        weights$choices, selected = shiny::isolate(if (length(weights$chosen)) input$nv_weight else character()), inline = TRUE)
    })
    nv_file_table <- shiny::reactive({
      shiny::req(nv_source())
      raw <- nv_raw()
      if (failed(raw)) stop(raw)
      columns <- inv_demand_columns(names(raw))
      for (field in c("demand", "probability", "frequency")) if (length(columns[[field]]) > 1L) inv_stop(
        "The demand file has several ", field, " columns (", paste(columns[[field]], collapse = ", "), "). Keep one of them.")
      if (!length(columns$demand)) inv_stop("The demand file needs a Demand column (found: ", paste(utils::head(names(raw), 5L), collapse = ", "), ").")
      d_col <- columns$demand
      p_col <- columns$probability
      f_col <- columns$frequency
      demand <- inv_parse_numbers(raw[[d_col]], "Demand")
      if (!length(c(p_col, f_col))) inv_stop("The demand file needs a Probability (or Frequency) column.")
      weights <- nv_weights()
      if (weights$conflict && !length(weights$chosen)) inv_stop("The ", p_col, " and ", f_col,
        " columns of the file give different distributions. Choose the one to use.")
      source <- if (length(weights$chosen)) weights$chosen else if (length(p_col)) "probability" else "frequency"
      probability <- if (source == "probability") inv_parse_numbers(raw[[p_col]], "Probability") else {
        freq <- inv_parse_numbers(raw[[f_col]], "Frequency")
        if (any(is.na(freq)) || any(freq < 0) || sum(freq) <= 0) inv_stop("Frequencies must be non-negative with a positive total.")
        freq / sum(freq)
      }
      structure(data.frame(demand = demand, probability = probability), source = if (source == "probability") p_col else f_col)
    })
    newsvendor <- shiny::reactive(tryCatch({
      distribution <- if (identical(input$nv_dist, "discrete")) {
        table <- if (identical(input$nv_table_source, "file")) {
          if (is.null(nv_source())) inv_stop("Upload a demand and probability file or enter the table.")
          nv_file_table()
        } else {
          raw <- inv_table_numbers(input$nv_table, "Discrete demand", c("demand", "probability"))
          data.frame(demand = inv_parse_numbers(raw$demand, "Demand"), probability = inv_parse_numbers(raw$probability, "Probability"))
        }
        list(type = "discrete", table = table)
      } else list(type = "normal", mean = input$nv_mean, sd = input$nv_sd)
      # The penalty is optional, so an empty field counts as zero.
      penalty <- if (length(input$nv_penalty) && !is.na(input$nv_penalty)) input$nv_penalty else 0
      result <- inv_newsvendor(input$nv_cost, input$nv_price, input$nv_salvage, penalty, input$nv_start, distribution)
      result$source <- attr(distribution$table, "source")
      result
    }, error = identity))
    nv_policy <- shiny::reactive({
      r <- available(newsvendor())
      rows <- rbind(
        inv_policy_row("Overage cost c_o = c - v", r$overage, "per unit"),
        inv_policy_row("Underage cost c_u = p - c + penalty", r$underage, "per unit"),
        inv_policy_row("Critical ratio c_u / (c_u + c_o)", r$critical_ratio, ""),
        if (!is.na(r$z)) inv_policy_row("z for the critical ratio", r$z, ""),
        inv_policy_row("Optimal stock level Q* (unrounded)", r$q_star, "units"),
        inv_policy_row("Target stock level (rounded up)", r$target, "units"),
        inv_policy_row("Starting inventory u", r$starting, "units"),
        inv_policy_row("Units to order", r$order, "units"),
        inv_policy_row("Stock at the start of the period", r$stock, "units"),
        inv_policy_row("Expected leftover units", r$expected_over, "units"),
        inv_policy_row("Expected short units", r$expected_short, "units"),
        inv_policy_row("Expected mismatch cost (c_o x leftover + c_u x short)", r$expected_loss, "per period"))
      rows
    })
    output$nv_summary <- shiny::renderUI({
      r <- newsvendor()
      sentence <- if (!failed(r)) {
        if (r$order > 0) sprintf("Order %s more units before the selling period to start with %s units (critical ratio %s).",
          fmt(r$order), fmt(r$stock), fmt(r$critical_ratio))
        else sprintf("Do not order: the starting stock of %s units already covers the target of %s units (critical ratio %s).",
          fmt(r$starting), fmt(r$target), fmt(r$critical_ratio))
      }
      notes <- if (!failed(r)) c(
        if (length(r$source)) sprintf("The distribution comes from the %s column of the file.", r$source),
        if (r$distribution == "discrete") "Discrete demand: Q* is the smallest demand value whose cumulative probability reaches the critical ratio.",
        if (r$distribution == "normal" && r$sd == 0) "With zero standard deviation demand is certain, so the target equals the mean.",
        if (r$stock > r$target) "The starting inventory already exceeds the target; the expected cost uses the actual starting stock.")
      report(r, sentence, notes)
    })
    output$nv_table_out <- DT::renderDT(inv_datatable(nv_policy()), server = FALSE)
    pp_chart_server(input, output, session, "nv_plot", "Demand distribution", function(size) {
      r <- available(newsvendor())
      if (r$distribution == "normal" && r$sd > 0) {
        x <- seq(max(0, r$mean - 4 * r$sd), r$mean + 4 * r$sd, length.out = 300)
        density <- data.frame(x = x, y = stats::dnorm(x, r$mean, r$sd))
        ggplot2::ggplot(density, ggplot2::aes(x, y)) + ggplot2::geom_line(colour = "#2f6690", linewidth = 0.9) +
          ggplot2::geom_area(data = density[density$x <= r$target, ], fill = "#81a4cd", alpha = 0.4) +
          ggplot2::geom_vline(xintercept = r$target, colour = "#b5651d", linewidth = 1) +
          ggplot2::geom_vline(xintercept = r$starting, colour = "grey40", linetype = "dotted") +
          ggplot2::annotate("text", x = r$target, y = max(density$y), label = paste("Target", fmt(r$target)), hjust = -0.1, colour = "#b5651d") +
          ggplot2::labs(x = "Demand in the period (units)", y = "Probability density",
            caption = sprintf("Shaded area = P(demand <= target) >= critical ratio %s. Dotted line: starting inventory.", fmt(r$critical_ratio))) +
          ggplot2::theme_minimal(base_size = size)
      } else {
        table <- if (!is.null(r$table)) r$table else data.frame(demand = r$mean, probability = 1, cumulative = 1, target = TRUE)
        # Certain demand is one value. The axis keeps some room so its bar stays a bar.
        single_value <- nrow(table) == 1L
        ggplot2::ggplot(table, ggplot2::aes(demand, probability)) +
          ggplot2::geom_col(ggplot2::aes(fill = target), width = max(1, diff(range(table$demand)) / 25)) +
          ggplot2::geom_step(ggplot2::aes(y = cumulative), direction = "hv", colour = "#24384b") +
          ggplot2::geom_point(ggplot2::aes(y = cumulative), colour = "#24384b") +
          ggplot2::geom_hline(yintercept = r$critical_ratio, linetype = "dashed", colour = "#b5651d") +
          ggplot2::scale_fill_manual(values = c(`TRUE` = "#b5651d", `FALSE` = "#81a4cd"), labels = c(`TRUE` = "Target", `FALSE` = "Other demand values")) +
          ggplot2::labs(x = "Demand in the period (units)", y = "Probability", fill = NULL,
            caption = sprintf("Dashed line: critical ratio %s. Line with points: cumulative probability.", fmt(r$critical_ratio))) +
          (if (single_value) ggplot2::expand_limits(x = table$demand + c(-1, 1) * max(5, 0.1 * table$demand))) +
          ggplot2::theme_minimal(base_size = size) + ggplot2::theme(legend.position = "bottom")
      }
    }, function(x, panel) {
      r <- available(newsvendor())
      if (r$distribution == "normal" && r$sd > 0) {
        x <- max(0, x)
        return(list(x = x, lines = c(Demand = fmt(x, 1), "P(demand <= this)" = fmt(stats::pnorm(x, r$mean, r$sd), 4))))
      }
      shiny::req(r$table)
      row <- r$table[which.min(abs(r$table$demand - x)), ]
      list(x = row$demand, lines = c(Demand = fmt(row$demand), Probability = fmt(row$probability), Cumulative = fmt(row$cumulative)))
    })

    # ---- downloads: only offered while the current inputs give a valid result
    with_item <- function(table, item, method) cbind(Item = item, Method = method, table, stringsAsFactors = FALSE)
    downloads <- list(
      abc = list(result = abc, table = function() abc_table(), sheet = "ABC", file = "inventory-abc"),
      eoq = list(result = eoq, table = function() with_item(eoq_policy(), eoq()$item, "EOQ"), sheet = "Policy", file = "inventory-policy-eoq"),
      epq = list(result = epq, table = function() with_item(epq_policy(), epq()$item, "EPQ"), sheet = "Policy", file = "inventory-policy-epq"),
      discount = list(result = discount, table = function() rbind(
        with_item(discount_policy(), discount()$item, "All-units discount")), sheet = "Policy", file = "inventory-policy-discount"),
      nv = list(result = newsvendor, table = function() with_item(nv_policy(), "Single-period item",
        if (length(newsvendor()$source)) sprintf("Newsvendor (%s column)", newsvendor()$source) else "Newsvendor"), sheet = "Policy", file = "inventory-policy-newsvendor"))
    download_count <- shiny::reactiveVal(0L)
    lapply(names(downloads), function(prefix) {
      spec <- downloads[[prefix]]
      output[[paste0(prefix, "_download_ui")]] <- shiny::renderUI({
        if (failed(spec$result())) return(shiny::helpText("Downloads are available once the inputs are valid."))
        label <- if (prefix == "abc") "ABC table" else "policy table"
        shiny::div(style = "margin: 8px 0;",
          shiny::downloadButton(ns(paste0(prefix, "_csv")), paste("Download", label, "(CSV)")),
          if (inv_excel_available()) shiny::downloadButton(ns(paste0(prefix, "_xlsx")), "Excel"))
      })
      for (format in c("csv", "xlsx")) local({
        f <- format
        output[[paste0(prefix, "_", f)]] <- shiny::downloadHandler(
          filename = function() paste0(spec$file, ".", f),
          content = function(file) {
            if (failed(spec$result())) inv_stop(conditionMessage(spec$result()))
            inv_write_download(spec$table(), file, f, spec$sheet)
            download_count(shiny::isolate(download_count()) + 1L)
          })
      })
    })

    inv_guide_server(input, output, session, list(eoq = eoq, epq = epq, discount = discount,
      newsvendor = newsvendor, abc = abc, downloads = download_count))

    list(abc = abc, single = single, eoq = eoq, epq = epq, discount = discount, newsvendor = newsvendor,
         eoq_policy = eoq_policy, epq_policy = epq_policy, discount_table = discount_table,
         discount_policy = discount_policy, nv_policy = nv_policy, abc_table = abc_table, items = items, eoq_all = eoq_all)
  })
}
