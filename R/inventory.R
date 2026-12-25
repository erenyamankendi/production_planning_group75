# Inventory Planning module (Assignment 5): ABC, EOQ and reorder point, EPQ,
# all-units quantity discount and the single-period newsvendor model.
# Calculations live in inventory_core.R; this file reads inputs and formats results.

inv_side_title <- function(text) shiny::tags$div(class = "pp-side-title", text)

inv_download_ui <- function(ns, prefix) shiny::uiOutput(ns(paste0(prefix, "_download_ui")))

inventory_ui <- function(id) {
  ns <- shiny::NS(id)
  abc_example <- data.frame(Item = c("Z", "X", "Y"), Demand = c(5, 8, 3), Unit_cost = c(1, 10, 5))
  breaks_example <- data.frame(Min_quantity = c(1, 150, 500), Unit_price = c(10, 9.9, 9.8))
  discrete_example <- data.frame(Demand = c(50, 100, 150), Probability = c(0.2, 0.5, 0.3))

  # A manual box is shown unless the selected file item already provides that value.
  manual_only <- function(field, ...) shiny::conditionalPanel(
    sprintf("(output.supplied || '').indexOf('|%s|') < 0", field), ns = ns, ...)

  sidebar <- shiny::column(3, class = "pp-data-sidebar",
    inv_side_title("Item data"),
    shiny::fileInput(ns("file"), "Upload item list (Excel or CSV)", accept = c(".xlsx", ".csv")),
    shiny::uiOutput(ns("worksheet_ui")),
    shiny::uiOutput(ns("mapping_ui")),
    shiny::uiOutput(ns("file_status")),
    shiny::downloadLink(ns("template"), "Download an item list template (CSV)"),
    inv_side_title("Time units"),
    shiny::selectInput(ns("demand_unit"), "Demand is given per", inv_time_units, "year"),
    shiny::selectInput(ns("lead_unit"), "Lead time is given in", inv_time_units, "day"),
    shiny::numericInput(ns("working_days"), "Working days per year", 250, min = 1),
    shiny::selectInput(ns("display_unit"), "Show cycle times in", inv_time_units, "day"),
    shiny::helpText("All values are converted to years before any calculation: 1 year = 52 weeks = 12 months = the working days above."),
    inv_side_title("Single item (EOQ, EPQ, discount)"),
    shiny::radioButtons(ns("item_source"), NULL,
      c("Manual input" = "manual", "Item from the uploaded list" = "file")),
    shiny::conditionalPanel("input.item_source === 'file'", ns = ns, shiny::uiOutput(ns("item_picker")),
      shiny::helpText("Values that the file gives for this item are used as they are, so their boxes are hidden. The boxes below fill in what the file does not give.")),
    manual_only("demand", shiny::numericInput(ns("demand"), "Demand (lambda)", 1000, min = 0)),
    manual_only("unit_cost", shiny::numericInput(ns("unit_cost"), "Unit cost c", 10, min = 0)),
    manual_only("order_cost", shiny::numericInput(ns("order_cost"), "Ordering / setup cost S per order", 10, min = 0)),
    manual_only("holding", shiny::tagList(
      shiny::radioButtons(ns("holding_mode"), "Holding cost",
        c("Interest rate I x unit cost c" = "rate", "Enter h directly" = "direct"), inline = FALSE),
      shiny::conditionalPanel("input.holding_mode === 'rate'", ns = ns,
        shiny::numericInput(ns("holding_rate"), "Annual holding rate I (%)", 20, min = 0)),
      shiny::conditionalPanel("input.holding_mode === 'direct'", ns = ns,
        shiny::numericInput(ns("holding"), "Holding cost h per unit per year", 2, min = 0)))),
    manual_only("lead_time", shiny::numericInput(ns("lead_time"), "Lead time (tau)", 63.2, min = 0)),
    shiny::tags$h5("Values used in the calculation"),
    shiny::uiOutput(ns("inputs_status")),
    shiny::uiOutput(ns("inputs_used")))

  result_block <- function(prefix, plot_alt_height = "380px") shiny::tagList(
    shiny::uiOutput(ns(paste0(prefix, "_summary"))),
    shiny::fluidRow(
      shiny::column(5, shiny::h4("Results"), DT::DTOutput(ns(paste0(prefix, "_table"))), inv_download_ui(ns, prefix)),
      shiny::column(7, shiny::h4("Inventory level over time"), shiny::plotOutput(ns(paste0(prefix, "_plot")), height = plot_alt_height))))

  methods <- shiny::tabsetPanel(id = ns("method"),
    shiny::tabPanel("ABC analysis", value = "abc", shiny::br(),
      shiny::fluidRow(
        shiny::column(4,
          shiny::radioButtons(ns("abc_source"), "Item list",
            c("Table below" = "table", "Uploaded item list" = "file")),
          shiny::conditionalPanel("input.abc_source !== 'file'", ns = ns,
            facility_table_input(ns("abc_table"), "Items (code, demand, unit cost)", abc_example,
              help = "Demand uses the time unit chosen on the left and is converted to annual demand.")),
          shiny::conditionalPanel("input.abc_source === 'file'", ns = ns,
            shiny::helpText("The items come from the uploaded list and the column choices on the left. Demand uses the time unit chosen there and is converted to annual demand.")),
          shiny::numericInput(ns("a_limit"), "Class A limit (% of $ volume)", 80, min = 0, max = 100),
          shiny::numericInput(ns("b_limit"), "Class B limit (% of $ volume)", 95, min = 0, max = 100),
          shiny::helpText("An item is placed in a class when its cumulative share, including itself, is at or below the limit.")),
        shiny::column(8, shiny::uiOutput(ns("abc_summary")), DT::DTOutput(ns("abc_result")), inv_download_ui(ns, "abc"),
          shiny::h4("Pareto chart"), shiny::plotOutput(ns("abc_plot"), height = "330px")))),
    shiny::tabPanel("EOQ and reorder point", value = "eoq", shiny::br(),
      result_block("eoq"),
      shiny::uiOutput(ns("eoq_all_ui"))),
    shiny::tabPanel("Production lot size (EPQ)", value = "epq", shiny::br(),
      shiny::fluidRow(
        shiny::column(4, manual_only("production", shiny::numericInput(ns("production"), "Production rate P", 2000, min = 0)),
          shiny::conditionalPanel("(output.supplied || '').indexOf('|production|') >= 0", ns = ns,
            shiny::helpText("The production rate P of this item comes from the uploaded list."))),
        shiny::column(4, shiny::selectInput(ns("production_unit"), "Production rate is given per", inv_time_units, "year")),
        shiny::column(4, shiny::helpText("The setup cost is the ordering / setup cost S on the left. Production must be faster than demand (P > lambda)."))),
      result_block("epq")),
    shiny::tabPanel("Quantity discount", value = "discount", shiny::br(),
      shiny::fluidRow(
        shiny::column(4,
          facility_table_input(ns("breaks"), "All-units price breaks", breaks_example,
            help = "One row per price range: the smallest order quantity for the price and the unit price. Add any number of rows in increasing quantity order."),
          shiny::helpText("Demand, S and the holding cost come from the left. With I x c, each price has its own holding cost.")),
        shiny::column(8, shiny::uiOutput(ns("discount_summary")), DT::DTOutput(ns("discount_table")),
          inv_download_ui(ns, "discount"),
          shiny::h4("Annual cost curves of all prices"), shiny::plotOutput(ns("discount_plot"), height = "340px")))),
    shiny::tabPanel("Newsvendor (single period)", value = "newsvendor", shiny::br(),
      shiny::fluidRow(
        shiny::column(4,
          shiny::numericInput(ns("nv_cost"), "Unit cost c", 10, min = 0),
          shiny::numericInput(ns("nv_price"), "Selling price p", 16, min = 0),
          shiny::numericInput(ns("nv_salvage"), "Salvage value v", 6, min = 0),
          shiny::numericInput(ns("nv_penalty"), "Penalty per lost customer (optional)", 0, min = 0),
          shiny::numericInput(ns("nv_start"), "Starting inventory u", 20, min = 0),
          shiny::radioButtons(ns("nv_dist"), "Demand distribution", c("Normal" = "normal", "Discrete table" = "discrete"), inline = TRUE),
          shiny::conditionalPanel("input.nv_dist === 'normal'", ns = ns,
            shiny::numericInput(ns("nv_mean"), "Mean demand", 100, min = 0),
            shiny::numericInput(ns("nv_sd"), "Standard deviation", 20, min = 0)),
          shiny::conditionalPanel("input.nv_dist === 'discrete'", ns = ns,
            shiny::radioButtons(ns("nv_table_source"), NULL, c("Enter the table" = "table", "Upload Excel or CSV" = "file"), inline = TRUE),
            shiny::conditionalPanel("input.nv_table_source === 'file'", ns = ns,
              shiny::fileInput(ns("nv_file"), "Demand and probability file", accept = c(".xlsx", ".csv")),
              shiny::helpText("Use the columns Demand and Probability. Frequencies are accepted and converted to probabilities.")),
            shiny::conditionalPanel("input.nv_table_source === 'table'", ns = ns,
              facility_table_input(ns("nv_table"), "Discrete demand", discrete_example))),
          shiny::helpText("The newsvendor model covers one selling period, so its inputs are separate from the annual item data.")),
        shiny::column(8, shiny::uiOutput(ns("nv_summary")), DT::DTOutput(ns("nv_table_out")),
          inv_download_ui(ns, "nv"),
          shiny::h4("Demand distribution and order target"), shiny::plotOutput(ns("nv_plot"), height = "320px")))))

  shiny::tagList(shiny::h3("Inventory Planning"),
    pp_presentation_hint("Planner's question", "How much to order, when to order, and what the policy costs. Order quantities and reorder points are rounded up to whole units and the costs are recalculated for the rounded policy."),
    shiny::fluidRow(sidebar, shiny::column(9, methods)),
    shiny::uiOutput(ns("guide")))
}

# ---------------------------------------------------------------- input helpers

inv_read_items <- function(path, filename, sheet = NULL) {
  extension <- tolower(tools::file_ext(filename))
  if (extension == "xlsx") {
    data <- pp_read_excel_table(path, sheet)
  } else if (extension == "csv") {
    lines <- tryCatch(pp_csv_lines(path), error = function(e) inv_stop(conditionMessage(e)))
    counts <- vapply(c(",", ";", "\t"), function(sep) {
      connection <- textConnection(utils::head(lines, 10L), encoding = "UTF-8")
      on.exit(close(connection))
      fields <- utils::count.fields(connection, sep = sep, quote = '"', comment.char = "")
      fields <- fields[!is.na(fields)]
      if (length(fields) && fields[1] > 1L && all(fields == fields[1])) fields[1] else 0
    }, numeric(1))
    if (all(counts == 0)) inv_stop("The CSV file needs a header row and the same number of columns in every row.")
    # Read every column as text so item codes keep leading zeros.
    data <- tryCatch(pp_read_csv_table(lines, c(",", ";", "\t")[which.max(counts)], colClasses = "character",
      na.strings = c("", "NA"), strip.white = TRUE), error = function(e) inv_stop(conditionMessage(e)))
  } else inv_stop("Upload an .xlsx or .csv file.")
  if (!ncol(data) || !nrow(data)) inv_stop("The file contains no data rows.")
  if (any(!nzchar(trimws(names(data)))) || anyDuplicated(names(data))) inv_stop("Column names must be non-empty and unique.")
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

inv_guess_columns <- function(headers) {
  key <- gsub("[^a-z]", "", tolower(headers))
  patterns <- list(code = "item|code|sku|part|product|name", order_cost = "order|setup",
    holding = "hold|carry", production = "production|prodrate", lead_time = "lead",
    demand = "demand|usage|quantity|qty|sales", unit_cost = "unitcost|price|cost|value")
  taken <- character()
  guess <- list()
  for (field in names(patterns)) {
    hit <- setdiff(headers[grepl(patterns[[field]], key)], taken)
    guess[[field]] <- if (length(hit)) hit[1] else ""
    taken <- c(taken, guess[[field]])
  }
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
inv_pareto_plot <- function(result) {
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
    ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(legend.position = "bottom",
      axis.text.x = if (!many && n > 12L) ggplot2::element_text(angle = 90, hjust = 1, vjust = 0.5) else ggplot2::element_text())
}

inv_rounding_note <- function(r) {
  if (abs(r$q - r$q_star) < 1e-9 * max(1, r$q_star)) return(sprintf("Q* = %s is already a whole number, so no rounding cost arises.", inv_fmt(r$q_star, 4)))
  sprintf("Rounding Q* = %s up to %s raises the annual relevant cost from %s to %s.", inv_fmt(r$q_star, 4), inv_fmt(r$q),
    inv_fmt(r$optimal_costs[["relevant"]], 4), inv_fmt(r$costs[["relevant"]], 4))
}

inv_policy_row <- function(measure, value, unit = "") data.frame(Measure = measure, Value = value, Unit = unit, stringsAsFactors = FALSE)

# ---------------------------------------------------------------- server

inventory_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    failed <- function(x) inherits(x, "error")
    available <- function(x) {
      shiny::req(!failed(x))
      x
    }
    report <- function(result, sentence, notes = NULL) {
      if (failed(result)) return(shiny::div(class = "alert alert-warning", role = "alert", conditionMessage(result)))
      shiny::tagList(shiny::p(class = "pp-hint", shiny::tags$strong("Policy"), sentence),
        lapply(notes, function(note) shiny::p(class = "help-block", note)))
    }
    fmt <- function(x, digits = 4) inv_fmt(x, digits)
    W <- shiny::reactive(input$working_days)
    display_unit <- shiny::reactive(input$display_unit)
    time_text <- function(years) {
      value <- tryCatch(inv_years_to_unit(years, display_unit(), W()), error = function(e) NA_real_)
      paste(fmt(value, 2), inv_unit_name(display_unit(), plural = !isTRUE(all.equal(value, 1))))
    }

    # ---- uploaded item list
    worksheets <- shiny::reactive({
      shiny::req(input$file)
      if (tolower(tools::file_ext(input$file$name)) != "xlsx") return(character())
      tryCatch(readxl::excel_sheets(input$file$datapath), error = function(e) character())
    })
    output$worksheet_ui <- shiny::renderUI({
      sheets <- worksheets()
      if (length(sheets) > 1L) shiny::selectInput(ns("worksheet"), "Excel worksheet", sheets)
    })
    raw_items <- shiny::reactive({
      shiny::req(input$file)
      tryCatch({
        sheets <- worksheets()
        sheet <- NULL
        if (tolower(tools::file_ext(input$file$name)) == "xlsx") {
          if (!length(sheets)) inv_stop("The Excel worksheets could not be read.")
          sheet <- if (!is.null(input$worksheet) && input$worksheet %in% sheets) input$worksheet else sheets[1L]
        }
        inv_read_items(input$file$datapath, input$file$name, sheet)
      }, error = identity)
    })
    shiny::observeEvent(input$file, {
      shiny::updateRadioButtons(session, "abc_source", selected = "file")
      shiny::updateRadioButtons(session, "item_source", selected = "file")
    })
    output$mapping_ui <- shiny::renderUI({
      raw <- raw_items()
      if (failed(raw)) return(NULL)
      guess <- inv_guess_columns(names(raw))
      choices <- c("(not in file)" = "", names(raw))
      shiny::tags$details(class = "pp-details", open = "open", shiny::tags$summary("File columns"),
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
    output$file_status <- shiny::renderUI({
      if (is.null(input$file)) return(shiny::helpText("Columns: item code, demand and unit cost. Optional: S, h, P and lead time per item."))
      data <- items()
      if (failed(data)) return(shiny::div(class = "alert alert-warning", conditionMessage(data)))
      notes <- attr(raw_items(), "pp_note_rows")
      shiny::div(class = "pp-chips", shiny::span(class = "pp-chip", input$file$name),
        shiny::span(class = "pp-chip", sprintf("%d item%s", nrow(data), if (nrow(data) == 1L) "" else "s")),
        if (length(notes)) shiny::span(class = "pp-chip pp-chip-note", sprintf("%d note row%s below the table not imported",
          length(notes), if (length(notes) == 1L) "" else "s")))
    })
    output$template <- shiny::downloadHandler(filename = "inventory-items-template.csv", content = function(file) {
      utils::write.csv(data.frame(Item_code = c("X", "Y", "Z"), Demand = c(8, 3, 5), Unit_cost = c(10, 5, 1),
        Ordering_cost = c(10, 10, 10), Holding_cost = c(2, 1, 0.2), Production_rate = c(NA, NA, NA),
        Lead_time = c(5, 5, 5)), file, row.names = FALSE, na = "")
    })
    output$item_picker <- shiny::renderUI({
      data <- items()
      if (is.null(input$file)) return(shiny::helpText("Upload an item list first."))
      if (failed(data)) return(NULL)
      shiny::selectInput(ns("item"), "Item", stats::setNames(seq_len(nrow(data)), data$code))
    })

    # ---- single-item inputs (manual or from the selected file row)
    single <- shiny::reactive(tryCatch({
      units <- list(demand = input$demand_unit, lead = input$lead_unit)
      row <- NULL
      if (identical(input$item_source, "file")) {
        if (is.null(input$file)) inv_stop("Upload an item list or switch to manual input.")
        data <- items()
        if (failed(data)) stop(data)
        index <- suppressWarnings(as.integer(input$item))
        if (is.na(index) || index < 1L || index > nrow(data)) inv_stop("Select an item from the uploaded list.")
        row <- data[index, , drop = FALSE]
      }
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
      s <- single()
      row <- if (failed(s)) NULL else s$row
      if (is.null(row)) return("")
      fields <- setdiff(names(inv_item_fields), "code")
      paste0("|", paste(fields[!vapply(fields, function(field) is.na(row[[field]]), logical(1))], collapse = "|"), "|")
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
        if (is.null(input$file)) inv_stop("Upload an item list or use the table.")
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
      result$source <- if (identical(input$abc_source, "file")) input$file$name else "table"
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
    output$abc_plot <- shiny::renderPlot(inv_pareto_plot(available(abc())),
      alt = "Pareto chart: annual dollar volume of each item as bars, the cumulative percentage as a line and the class limits.")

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
      sprintf("Order %s units when the inventory position falls to %s units; this happens about every %s.",
        fmt(r$q), fmt(r$r), time_text(r$cycle_years))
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
    output$eoq_plot <- shiny::renderPlot({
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
        ggplot2::expand_limits(y = 0) + ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(legend.position = "bottom")
    }, alt = "On-hand stock and inventory position over three order cycles with the reorder point.")

    # Policy table for every item in the uploaded list.
    eoq_all <- shiny::reactive({
      data <- items()
      shiny::req(!is.null(input$file), !failed(data))
      columns <- c("Annual demand", "Unit cost", "S", "h", "Q*", "Q", "Orders per year", "Time between orders", "R",
        "Orders on the way", "On-hand at reorder", "Annual relevant cost")
      values <- matrix(NA_real_, nrow(data), length(columns), dimnames = list(NULL, columns))
      status <- rep("OK", nrow(data))
      for (i in seq_len(nrow(data))) {
        outcome <- tryCatch({
          demand <- inv_rate_per_year(data$demand[i], input$demand_unit, W())
          S <- if (!is.na(data$order_cost[i])) data$order_cost[i] else input$order_cost
          h <- if (!is.na(data$holding[i])) data$holding[i] else inv_holding(input$holding_mode, input$holding, input$holding_rate, data$unit_cost[i])$h
          lead <- inv_duration_years(if (!is.na(data$lead_time[i])) data$lead_time[i] else input$lead_time, input$lead_unit, W())
          r <- inv_eoq(demand, S, h, data$unit_cost[i], lead)
          row <- c(r$demand, data$unit_cost[i], S, h, r$q_star, r$q, r$orders_per_year,
            inv_years_to_unit(r$cycle_years, display_unit(), W()), r$r, r$on_order, r$on_hand_trigger, r$costs[["relevant"]])
          if (length(row) != length(columns)) inv_stop("A value needed for this item is missing; check the inputs on the left.")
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
      if (is.null(input$file) || failed(data)) return(NULL)
      shiny::tagList(shiny::h4("Policy table for all items in the uploaded list"),
        shiny::helpText(sprintf("Missing S, h or lead time values use the inputs on the left. Time between orders is in %s.", inv_unit_name(display_unit()))),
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
    output$epq_plot <- shiny::renderPlot({
      r <- available(epq())
      path <- inv_epq_path(r)
      path$time <- inv_years_to_unit(path$time, display_unit(), W())
      ggplot2::ggplot(path, ggplot2::aes(time, level)) + ggplot2::geom_line(colour = "#2f6690", linewidth = 0.9) +
        ggplot2::geom_hline(yintercept = r$max_inventory, linetype = "dotted", colour = "grey40") +
        ggplot2::annotate("text", x = 0, y = r$max_inventory, label = paste("Maximum inventory", fmt(r$max_inventory)), vjust = -0.5, hjust = 0) +
        ggplot2::labs(x = sprintf("Time (%s)", inv_unit_name(display_unit())), y = "On-hand units") +
        ggplot2::expand_limits(y = 0) + ggplot2::theme_minimal(base_size = 14)
    }, alt = "Inventory rises during production uptime and falls during downtime over three cycles.")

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
        `Total annual cost` = t$total, Selected = ifelse(t$best, "Best", ""), check.names = FALSE)
    })
    output$discount_summary <- shiny::renderUI({
      r <- discount()
      sentence <- if (!failed(r)) sprintf("Order %s units at %s per unit; the total annual cost including purchases is %s, the lowest of the %d price ranges.",
        fmt(r$q), fmt(r$price), fmt(r$total, 2), nrow(r$table))
      s <- single()
      notes <- if (!failed(r)) c(
        if (!failed(s)) sprintf("Prices come from the table, so the unit cost c on the left (%s) is not used on this tab.%s", fmt(s$unit_cost),
          if (!any(abs(r$table$unit_price - s$unit_cost) <= 1e-9 * max(1, abs(s$unit_cost))))
            sprintf(" It differs from every price in the table: check that the price breaks belong to %s.",
              if (is.null(s$row)) "this item" else paste("item", s$label)) else ""),
        "A candidate below its range is raised to the range's first quantity; an EOQ above its range is capped at the range's last quantity and is never priced at the lower price.",
        if (r$tie) "Several candidates have the same lowest cost; the smaller order quantity is selected.")
      report(r, sentence, notes)
    })
    output$discount_table <- DT::renderDT(inv_datatable(discount_table(), list(column = "Selected", value = "Best")), server = FALSE)
    output$discount_plot <- shiny::renderPlot({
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
        ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(legend.position = "bottom")
    }, alt = "Annual total cost curves for every price with the valid ranges and the selected order quantity.")
    discount_policy <- shiny::reactive({
      r <- available(discount())
      rbind(inv_policy_row("Selected order quantity", r$q, "units"),
        inv_policy_row("Unit price at that quantity", r$price, "per unit"),
        inv_policy_row("Total annual cost including purchases", r$total, "per year"),
        inv_policy_row("Orders per year (average)", r$demand / r$q, "orders"),
        inv_policy_row("Time between orders", inv_years_to_unit(r$q / r$demand, display_unit(), W()), inv_unit_name(display_unit())))
    })

    # ---- Newsvendor
    nv_file_table <- shiny::reactive({
      shiny::req(input$nv_file)
      raw <- inv_read_items(input$nv_file$datapath, input$nv_file$name,
        if (tolower(tools::file_ext(input$nv_file$name)) == "xlsx") readxl::excel_sheets(input$nv_file$datapath)[1] else NULL)
      key <- tolower(names(raw))
      d_col <- which(grepl("demand", key))[1]
      p_col <- which(grepl("prob", key))[1]
      f_col <- which(grepl("freq|count", key))[1]
      if (is.na(d_col)) inv_stop("The demand file needs a Demand column.")
      demand <- inv_parse_numbers(raw[[d_col]], "Demand")
      if (!is.na(p_col)) {
        probability <- inv_parse_numbers(raw[[p_col]], "Probability")
      } else if (!is.na(f_col)) {
        freq <- inv_parse_numbers(raw[[f_col]], "Frequency")
        if (any(is.na(freq)) || any(freq < 0) || sum(freq) <= 0) inv_stop("Frequencies must be non-negative with a positive total.")
        probability <- freq / sum(freq)
      } else inv_stop("The demand file needs a Probability (or Frequency) column.")
      data.frame(demand = demand, probability = probability)
    })
    newsvendor <- shiny::reactive(tryCatch({
      distribution <- if (identical(input$nv_dist, "discrete")) {
        table <- if (identical(input$nv_table_source, "file")) {
          if (is.null(input$nv_file)) inv_stop("Upload a demand and probability file or enter the table.")
          nv_file_table()
        } else {
          raw <- inv_table_numbers(input$nv_table, "Discrete demand", c("demand", "probability"))
          data.frame(demand = inv_parse_numbers(raw$demand, "Demand"), probability = inv_parse_numbers(raw$probability, "Probability"))
        }
        list(type = "discrete", table = table)
      } else list(type = "normal", mean = input$nv_mean, sd = input$nv_sd)
      inv_newsvendor(input$nv_cost, input$nv_price, input$nv_salvage, input$nv_penalty %||% 0, input$nv_start, distribution)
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
        if (r$distribution == "discrete") "Discrete demand: Q* is the smallest demand value whose cumulative probability reaches the critical ratio.",
        if (r$distribution == "normal" && r$sd == 0) "With zero standard deviation demand is certain, so the target equals the mean.",
        if (r$stock > r$target) "The starting inventory already exceeds the target; the expected cost uses the actual starting stock.")
      report(r, sentence, notes)
    })
    output$nv_table_out <- DT::renderDT(inv_datatable(nv_policy()), server = FALSE)
    output$nv_plot <- shiny::renderPlot({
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
          ggplot2::theme_minimal(base_size = 14)
      } else {
        table <- if (!is.null(r$table)) r$table else data.frame(demand = r$mean, probability = 1, cumulative = 1, target = TRUE)
        ggplot2::ggplot(table, ggplot2::aes(demand, probability)) +
          ggplot2::geom_col(ggplot2::aes(fill = target), width = max(1, diff(range(table$demand)) / 25)) +
          ggplot2::geom_step(ggplot2::aes(y = cumulative), direction = "hv", colour = "#24384b") +
          ggplot2::geom_point(ggplot2::aes(y = cumulative), colour = "#24384b") +
          ggplot2::geom_hline(yintercept = r$critical_ratio, linetype = "dashed", colour = "#b5651d") +
          ggplot2::scale_fill_manual(values = c(`TRUE` = "#b5651d", `FALSE` = "#81a4cd"), labels = c(`TRUE` = "Target", `FALSE` = "Other demand values")) +
          ggplot2::labs(x = "Demand in the period (units)", y = "Probability", fill = NULL,
            caption = sprintf("Dashed line: critical ratio %s. Line with points: cumulative probability.", fmt(r$critical_ratio))) +
          ggplot2::theme_minimal(base_size = 14) + ggplot2::theme(legend.position = "bottom")
      }
    }, alt = "Demand distribution with the critical ratio and the target stock level.")

    # ---- downloads: only offered while the current inputs give a valid result
    with_item <- function(table, item, method) cbind(Item = item, Method = method, table, stringsAsFactors = FALSE)
    downloads <- list(
      abc = list(result = abc, table = function() abc_table(), sheet = "ABC", file = "inventory-abc"),
      eoq = list(result = eoq, table = function() with_item(eoq_policy(), eoq()$item, "EOQ"), sheet = "Policy", file = "inventory-policy-eoq"),
      epq = list(result = epq, table = function() with_item(epq_policy(), epq()$item, "EPQ"), sheet = "Policy", file = "inventory-policy-epq"),
      discount = list(result = discount, table = function() rbind(
        with_item(discount_policy(), discount()$item, "All-units discount")), sheet = "Policy", file = "inventory-policy-discount"),
      nv = list(result = newsvendor, table = function() with_item(nv_policy(), "Single-period item", "Newsvendor"), sheet = "Policy", file = "inventory-policy-newsvendor"))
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
