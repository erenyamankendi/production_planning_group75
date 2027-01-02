ap_cost_labels <- c(hiring = "Hiring cost per worker", firing = "Firing cost per worker",
                    holding = "Holding cost per planning unit per period",
                    regular = "Regular time cost",
                    overtime = "Overtime premium per planning unit",
                    subcontract = "Subcontracting cost per planning unit")

# Densepack (Nahmias, aggregate planning): demand, working days, workforce, inventories, hiring, firing and holding.
ap_example <- function() list(
  periods = data.frame(Period = c("January", "February", "March", "April", "May", "June"),
    Demand = c(1280, 640, 900, 1200, 2000, 1400), Working_days = c(20, 24, 18, 26, 22, 15)),
  values = c(starting_workforce = 300, starting_inventory = 500, ending_inventory = 600, productivity = 0.14653,
    hiring = 500, firing = 1000, holding = 80, regular = 0, overtime = 150, subcontract = 200),
  # Our own values for step 3. The starting 300 workers cannot cover the demand alone, so transportation needs both limits.
  limits = c(overtime_limit = "200", subcontract_limit = "200"),
  families = data.frame(family = c("Family A", "Family B"), setup_cost = c(120, 80), annual_usage = c(6000, 3000),
    minimum = NA_real_, maximum = NA_real_, stringsAsFactors = FALSE))

aggregate_planning_ui <- function(id) {
  ns <- shiny::NS(id)
  number <- function(field, label, ...) shiny::numericInput(ns(field), label, NA_real_, min = 0, ...)
  grid <- function(...) shiny::div(class = "pp-grid", ...)
  next_step <- function(id, label) shiny::div(class = "pp-next", shiny::actionButton(ns(id), label, class = "btn-primary"))

  demand <- shiny::tagList(
    shiny::div(class = "pp-panel",
      shiny::radioButtons(ns("source"), "Where does the demand come from?", inline = TRUE,
        c("Excel or CSV file" = "file", "Enter manually" = "manual", "Use Forecasting Result" = "forecast")),
      shiny::div(class = "pp-inline", shiny::actionButton(ns("example"), "Load an example", class = "btn-sm"),
        pp_help("Fills all steps with the Densepack problem of Nahmias: six months, 300 workers and K = 0.14653.",
          "The problem gives no payroll, overtime or subcontracting cost. The regular time cost is 0, and the overtime (150) and subcontracting (200) costs are our own example values. So are the limits (200 units per period) and the two product families in step 3.")),
      shiny::conditionalPanel("input.source === 'file'", ns = ns,
        shiny::div(class = "pp-source-bar pp-flat",
          shiny::selectInput(ns("library_file"), "File", c("No file selected" = ""), selectize = FALSE),
          shiny::uiOutput(ns("worksheet_ui")),
          pp_more("Add another file", shiny::fileInput(ns("file"), NULL, accept = c(".xlsx", ".csv")))),
        pp_more("Which columns should the app read?", shiny::p(class = "help-block", "The app matches the columns of your file by itself. Change one only if it chose the wrong column."), grid(shiny::uiOutput(ns("columns_ui"), class = "pp-grid pp-wide"),
          shiny::conditionalPanel("output.is_csv === 'yes'", ns = ns, shiny::selectInput(ns("separator"), "CSV separator",
            c("Detect automatically" = "auto", "Comma" = ",", "Semicolon" = ";", "Tab" = "tab"))),
          shiny::conditionalPanel("output.is_csv === 'yes'", ns = ns, shiny::selectInput(ns("decimal"), "CSV decimal mark",
            c("Detect automatically" = "auto", "Point (.)" = ".", "Comma (,)" = ","))))),
        shiny::uiOutput(ns("left_out")),
        shiny::conditionalPanel("output.has_data === 'yes'", ns = ns, pp_edit_ui(ns, "edit", "Aggregate Planning")))),
    shiny::div(class = "pp-panel",
      shiny::h4("Periods"),
      shiny::conditionalPanel("input.source === 'file'", ns = ns,
        DT::DTOutput(ns("period_preview")), shiny::p(class = "help-block", "Double-click a period name to change it.")),
      shiny::conditionalPanel("input.source === 'manual'", ns = ns,
        facility_table_input(ns("manual_periods"), shiny::tagList("Periods, demand and working days", pp_extra_mark()),
          data.frame(Period = c("Month 1", "Month 2", "Month 3"), Demand = c(100, 120, 90), Working_days = c(20, 22, 18)), row = "period",
          help = "Replace the example values with your own. The row order is the planning order.")),
      shiny::conditionalPanel("input.source === 'forecast'", ns = ns,
        shiny::uiOutput(ns("forecast_source")),
        shiny::conditionalPanel("output.has_forecast === 'yes'", ns = ns,
          shiny::div(class = "pp-inline",
            shiny::numericInput(ns("forecast_days"), "Working days in every period", NA_real_, min = 0, step = 1, width = "210px"),
            shiny::actionButton(ns("days_from_file"), "Take working days from the file")),
          DT::DTOutput(ns("forecast_table")),
          shiny::p(class = "help-block", "Double-click working days or a period name to change one value."))),
      shiny::uiOutput(ns("demand_status"))),
    shiny::div(class = "pp-panel", shiny::h4("Units"),
      grid(shiny::textInput(ns("planning_unit"), "Planning quantity unit", "units"),
        shiny::textInput(ns("currency"), "Cost currency", "USD")),
      shiny::conditionalPanel("input.source !== 'forecast'", ns = ns,
        pp_more("The file uses other units",
          grid(shiny::textInput(ns("demand_unit"), "Demand unit", "units"), shiny::uiOutput(ns("demand_conversion_ui")),
            shiny::textInput(ns("days_unit"), "Working time unit", "days"), shiny::uiOutput(ns("days_conversion_ui"))),
          shiny::p(class = "help-block", "If a unit here is different, the app asks how to convert it.")))),
    next_step("to_costs", "Next: workforce and costs"))

  costs <- shiny::tagList(
    shiny::div(class = "pp-panel", shiny::h4("Workforce and inventory"),
      grid(number("starting_workforce", "Starting workforce (workers)", step = 1),
        number("starting_inventory", "Starting inventory"), number("ending_inventory", "Ending inventory target"),
        shiny::radioButtons(ns("ending_mode"), "Ending inventory rule", c("At least the target" = "minimum", "Exactly the target" = "exact")))),
    shiny::div(class = "pp-panel", shiny::h4("Productivity K"),
      shiny::radioButtons(ns("productivity_mode"), NULL, inline = TRUE,
        c("Enter K" = "manual", "Calculate K from past data" = "historical")),
      shiny::conditionalPanel("input.productivity_mode === 'manual'", ns = ns,
        grid(number("productivity", "K (units per worker per day)"))),
      shiny::conditionalPanel("input.productivity_mode === 'historical'", ns = ns,
        grid(number("past_production", "Units produced"), number("past_workers", "Workers", step = 1), number("past_days", "Working days", step = 1))),
      shiny::textOutput(ns("productivity_summary"))),
    shiny::div(class = "pp-panel", shiny::h4("Costs"), shiny::p("Enter 0 for a cost that does not apply."),
      grid(number("hiring", "Hiring cost per worker"), number("firing", "Firing cost per worker"),
        number("holding", "Holding cost per unit per period"), number("regular", "Regular time cost"),
        number("overtime", "Overtime premium per unit"), number("subcontract", "Subcontracting cost per unit")),
      shiny::radioButtons(ns("regular_basis"), "Regular time cost is entered", inline = TRUE,
        c("Per planning unit" = "unit", "Per worker per day (payroll)" = "worker_day")),
      shiny::textOutput(ns("regular_note")),
      pp_help("The overtime premium is added to the regular time cost of each unit."),
      shiny::uiOutput(ns("cost_check"))),
    next_step("to_plan", "Next: plan"))

  shiny::tagList(
    shiny::h3("Aggregate Planning"),
    shiny::tabsetPanel(id = ns("step"),
      shiny::tabPanel("1. Demand", value = "demand", demand),
      shiny::tabPanel("2. Workforce and costs", value = "costs", costs),
      shiny::tabPanel("3. Plan", value = "plan",
        ap_method_review_ui(ns("methods"), status = shiny::uiOutput(ns("status"))), ap_results_ui(shiny::NS(ns("methods")))),
      shiny::tabPanel(shiny::tagList("Compare plans", pp_extra_mark()), value = "compare", ap_compare_ui(ns("compare")))))
}

aggregate_planning_server <- function(id, forecast_offer = NULL, show_planning = NULL, library = NULL, reset = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    source_file <- pp_source_server(input, session, library, "aggregate")
    unit_text <- function(value) ap_normalize_unit(if (is.null(value)) "" else value, explicit = TRUE)
    number <- function(value, label, positive = FALSE, whole = FALSE) {
      if (length(value) != 1L || !is.numeric(value) || !is.finite(value) || value < 0 ||
          (positive && value == 0) || (whole && value != floor(value))) {
        requirement <- if (whole) "a non-negative whole number" else if (positive) "a positive number" else "a non-negative number"
        pp_stop(sprintf("Enter %s for %s.", requirement, label))
      }
      value
    }
    using_forecast <- shiny::reactive(identical(input$source, "forecast"))
    using_manual <- shiny::reactive(identical(input$source, "manual"))
    shiny::observeEvent(input$to_costs, shiny::updateTabsetPanel(session, "step", selected = "costs"))
    shiny::observeEvent(input$to_plan, shiny::updateTabsetPanel(session, "step", selected = "plan"))
    example_loaded <- shiny::reactiveVal(0L)
    shiny::observeEvent(input$example, {
      example <- ap_example()
      shiny::updateRadioButtons(session, "source", selected = "manual")
      shiny::updateRadioButtons(session, "productivity_mode", selected = "manual")
      shiny::updateRadioButtons(session, "regular_basis", selected = "unit")
      shiny::updateRadioButtons(session, "ending_mode", selected = "minimum")
      for (field in c("planning_unit", "demand_unit")) shiny::updateTextInput(session, field, value = "units")
      shiny::updateTextInput(session, "days_unit", value = "days")
      shiny::updateTextAreaInput(session, "manual_periods", value = facility_table_text(example$periods))
      for (field in names(example$values)) shiny::updateNumericInput(session, field, value = example$values[[field]])
      example_loaded(shiny::isolate(example_loaded()) + 1L)
      shiny::showNotification("The example is loaded. Open 3. Plan and click Run plan.", type = "message", duration = 3)
    })
    # A negative value is reported where it was typed, before the plan is run.
    output$cost_check <- shiny::renderUI({
      boxes <- c(starting_workforce = "Starting workforce", starting_inventory = "Starting inventory",
        ending_inventory = "Ending inventory target", productivity = "K", ap_cost_labels)
      wrong <- boxes[vapply(names(boxes), function(field) isTRUE(input[[field]] < 0), logical(1))]
      if (length(wrong)) shiny::div(class = "alert alert-danger", sprintf("These values cannot be negative: %s.", paste(wrong, collapse = ", ")))
    })
    transferred <- shiny::reactiveVal(NULL)
    pending <- shiny::reactiveVal(NULL)
    forecast_rows <- shiny::reactiveVal(NULL)
    forecast_redraw <- shiny::reactiveVal(0L)
    set_forecast <- function(rows) { forecast_rows(rows); forecast_redraw(shiny::isolate(forecast_redraw()) + 1L) }
    reset_count <- shiny::reactive(if (is.function(reset)) reset() else 0L)
    pp_on_reset(reset, function() { transferred(NULL); pending(NULL); set_forecast(NULL) })
    accept_forecast <- function(snapshot) {
      transferred(snapshot)
      set_forecast(data.frame(period = as.character(snapshot$period), demand = as.numeric(snapshot$demand),
        days = if (is.numeric(input$forecast_days) && length(input$forecast_days) == 1L) input$forecast_days else NA_real_, stringsAsFactors = FALSE))
      shiny::updateTabsetPanel(session, "step", selected = "demand")
      shiny::updateRadioButtons(session, "source", selected = "forecast")
      if (!is.null(show_planning)) show_planning()
    }
    if (!is.null(forecast_offer)) {
      shiny::observeEvent(forecast_offer(), {
        snapshot <- forecast_offer()
        if (is.null(source_file()) && !using_manual() && is.null(transferred())) {
          accept_forecast(snapshot)
          return()
        }
        pending(snapshot)
        shiny::showModal(shiny::modalDialog(
          title = "Switch planning demand to this forecast?",
          shiny::p(sprintf("Use the %s forecast for %s. Enter the working days, then run the plan again.", snapshot$series,
            if (length(snapshot$period) == 1L) paste("period", snapshot$period) else sprintf("%d periods (%s to %s)",
              length(snapshot$period), snapshot$period[1L], utils::tail(snapshot$period, 1L)))),
          shiny::p("Any uploaded file stays available under Excel or CSV file."),
          footer = shiny::tagList(shiny::actionButton(session$ns("cancel_forecast"), "Cancel"),
            shiny::actionButton(session$ns("apply_forecast"), "Use forecast", class = "btn-primary"))))
      })
      shiny::observeEvent(input$apply_forecast, {
        snapshot <- pending()
        shiny::req(snapshot)
        pending(NULL)
        shiny::removeModal()
        accept_forecast(snapshot)
      })
      shiny::observeEvent(input$cancel_forecast, {
        pending(NULL)
        shiny::removeModal()
      })
    }
    output$has_forecast <- shiny::renderText(if (is.null(transferred())) "no" else "yes")
    shiny::outputOptions(output, "has_forecast", suspendWhenHidden = FALSE)
    output$forecast_source <- shiny::renderUI({
      snapshot <- transferred()
      if (is.null(snapshot)) return(shiny::p("No forecast yet. Run one in Forecasting and choose Send to Aggregate Planning. To send several periods, raise Periods ahead to forecast first."))
      shiny::p(sprintf("From %s, %d period%s. Enter the planned working days of the plant.", snapshot$method, length(snapshot$period),
        if (length(snapshot$period) == 1L) "" else "s"))
    })
    shiny::observeEvent(input$forecast_days, {
      rows <- forecast_rows()
      if (is.null(rows) || !is.finite(input$forecast_days)) return()
      rows$days <- input$forecast_days
      set_forecast(rows)
    })
    shiny::observeEvent(input$days_from_file, {
      rows <- forecast_rows()
      data <- imported()
      column <- input$days_column %||% ""
      if (!is.data.frame(data) || !column %in% names(data)) return(shiny::showNotification("Choose a planning file and its working time column first (Excel or CSV file).", type = "warning"))
      if (!nzchar(unit_text(input$days_unit))) return(shiny::showNotification(sprintf(
        "The column %s does not say its unit. Choose Excel or CSV file above and enter the working time unit under Units first.", column), type = "warning"))
      factor <- if (days_conversion()) input$days_factor else 1
      if (!length(factor) || !is.finite(factor) || factor <= 0) return(shiny::showNotification(sprintf(
        "The column %s is in %s. Choose Excel or CSV file above and enter the conversion to working days under Units first.", column, unit_text(input$days_unit)), type = "warning"))
      days <- suppressWarnings(as.numeric(data[[column]])) * factor
      if (length(days) < nrow(rows)) return(shiny::showNotification(sprintf("The file has %d rows, but the forecast has %d periods.", length(days), nrow(rows)), type = "warning"))
      rows$days <- days[seq_len(nrow(rows))]
      set_forecast(rows)
      shiny::showNotification(sprintf("Working days taken from the first %d rows of the file.", nrow(rows)), type = "message")
    })
    output$forecast_table <- DT::renderDT({
      forecast_redraw()
      rows <- shiny::req(shiny::isolate(forecast_rows()))
      names(rows) <- c("Period", "Demand forecast", "Working days")
      DT::formatRound(DT::datatable(rows, rownames = FALSE, selection = "none", editable = list(target = "cell", disable = list(columns = 1L)),
        callback = pp_edit_callback(session$ns("forecast_table")),
        options = list(ordering = FALSE, pageLength = 12L, dom = if (nrow(rows) > 12L) "tp" else "t")), 2L, 2L)
    }, server = FALSE)
    shiny::observeEvent(input$forecast_table_cell_edit, {
      edit <- input$forecast_table_cell_edit
      rows <- forecast_rows()
      shiny::req(!is.null(rows), edit$row >= 1L, edit$row <= nrow(rows))
      reject <- function(text, value) {
        shiny::showNotification(text, type = "error")
        pp_show_cell(session, "forecast_table", edit, value)
      }
      if (edit$col == 0L) {
        name <- trimws(edit$value)
        if (!nzchar(name) || tolower(name) %in% tolower(rows$period[-edit$row])) return(reject("Enter a non-empty, unique period name.", rows$period[edit$row]))
        rows$period[edit$row] <- name
      } else if (edit$col == 2L) {
        value <- suppressWarnings(as.numeric(edit$value))
        if (!is.finite(value) || value < 0 || value != floor(value)) return(reject("Working days must be a non-negative whole number.", rows$days[edit$row]))
        rows$days[edit$row] <- value
      }
      forecast_rows(rows)
      pp_show_cell(session, "forecast_table", edit, rows[[edit$col + 1L]][edit$row])
    }, priority = 5)
    planning_unit <- shiny::reactive(unit_text(input$planning_unit))
    is_excel <- shiny::reactive({
      !is.null(source_file()) && tolower(tools::file_ext(source_file()$name)) == "xlsx"
    })
    output$is_csv <- shiny::renderText(if (is.null(source_file()) || is_excel()) "no" else "yes")
    shiny::outputOptions(output, "is_csv", suspendWhenHidden = FALSE)
    worksheet <- pp_sheet_server(input, session, source_file, "aggregate", "worksheet")
    output$worksheet_ui <- shiny::renderUI(worksheet$ui(always = TRUE))
    file_data <- shiny::reactive({
      file <- source_file()
      if (is.null(file)) return(NULL)
      tryCatch({
        if (is_excel()) {
          if (!length(worksheet$sheets())) pp_stop("The Excel worksheets could not be read.")
          pp_read_dataset(file$datapath, file$name, sheet = worksheet$sheet(), keep_summary = keep_summary(), first_row = first_row())
        } else {
          pp_read_dataset(file$datapath, file$name, separator = input$separator, decimal = input$decimal, keep_summary = keep_summary(), first_row = first_row())
        }
      }, error = identity)
    })
    keep_summary <- pp_left_out_server(input, output, session,
      shiny::reactive(paste(c(source_file()$datapath, worksheet$sheet()), collapse = "|")), function() file_data())
    first_row <- attr(keep_summary, "first_row")
    file_key <- shiny::reactive(paste(c(source_file()$datapath, worksheet$sheet(), input$separator, input$decimal, keep_summary(), first_row(), "none"), collapse = "|"))
    imported <- pp_edit_server(input, output, session, "edit", file_data, file_key, reset, typed_numbers = TRUE)
    output$has_data <- shiny::renderText(if (is.data.frame(file_data())) "yes" else "no")
    shiny::outputOptions(output, "has_data", suspendWhenHidden = FALSE)
    output$columns_ui <- shiny::renderUI({
      data <- file_data()
      if (!is.data.frame(data)) return(NULL)
      guesses <- ap_guess_columns(data)
      choices <- c("Select a column" = "", stats::setNames(names(data), names(data)))
      labels <- c(period = "Period column", demand = "Demand forecast column", days = "Working time column")
      lapply(names(labels), function(field) {
        shiny::selectInput(session$ns(paste0(field, "_column")), labels[[field]], choices,
                          selected = guesses[[field]], selectize = FALSE)
      })
    })
    shiny::observeEvent(list(reset_count(), file_data(), input$demand_column), {
      data <- file_data()
      shiny::req(is.data.frame(data), input$demand_column %in% names(data))
      unit <- ap_detect_units(data, input$demand_column, "")[["demand"]]
      if (!nzchar(unit)) unit <- "units" # Shown in the Units panel, where the user can change it.
      shiny::updateTextInput(session, "demand_unit", value = unit)
      shiny::updateTextInput(session, "planning_unit", value = unit)
    })
    days_unit <- function() {
      data <- file_data()
      shiny::req(is.data.frame(data), input$days_column %in% names(data))
      unit <- ap_detect_units(data, "", input$days_column)[["days"]]
      if (!nzchar(unit) && "day" %in% pp_header_times(input$days_column)) unit <- "days" # Working time alone can be hours, so the unit is asked.
      shiny::updateTextInput(session, "days_unit", value = unit)
    }
    shiny::observeEvent(list(reset_count(), file_data(), input$days_column), days_unit())
    # The box is shared with the manual table, which is in days.
    shiny::observeEvent(input$source, if (identical(input$source, "file") && unit_text(input$days_unit) %in% c("", "days")) days_unit())
    demand_conversion <- shiny::reactive({
      source <- unit_text(input$demand_unit)
      target <- unit_text(input$planning_unit)
      nzchar(source) && nzchar(target) && tolower(source) != tolower(target)
    })
    days_conversion <- shiny::reactive({
      unit <- unit_text(input$days_unit)
      nzchar(unit) && unit != "days"
    })
    output$demand_conversion_ui <- shiny::renderUI({
      if (demand_conversion()) {
        shiny::numericInput(session$ns("demand_factor"),
          sprintf("%s per 1 %s", unit_text(input$planning_unit), unit_text(input$demand_unit)), NA_real_, min = 0)
      }
    })
    output$days_conversion_ui <- shiny::renderUI({
      if (days_conversion()) {
        shiny::numericInput(session$ns("days_factor"),
          sprintf("Working days per 1 %s", unit_text(input$days_unit)), NA_real_, min = 0)
      }
    })
    manual_periods <- shiny::reactive({
      label <- "Periods, demand and working days"
      table <- facility_columns(facility_read_table(input$manual_periods, label), c("Period", "Demand", "Working_days"), label)
      table$Demand <- facility_numeric(table$Demand, paste(label, "(Demand)"))
      table$Working_days <- facility_numeric(table$Working_days, paste(label, "(Working_days)"))
      table
    })
    shiny::observeEvent(input$source, {
      if (using_manual() && !nzchar(unit_text(input$days_unit))) shiny::updateTextInput(session, "days_unit", value = "days")
    })
    shiny::outputOptions(output, "columns_ui", suspendWhenHidden = FALSE)
    renamed <- shiny::reactiveVal(NULL)
    shiny::observeEvent(list(reset_count(), imported(), input$period_column), renamed(NULL), priority = 10)
    named_periods <- function(labels) {
      if (using_forecast()) {
        snapshot <- transferred()
        if (is.null(snapshot)) pp_stop(paste("No forecast has been sent yet. Run a forecast in Forecasting and choose Send to Aggregate Planning,",
          "or select Excel or CSV file as the demand source."))
        rows <- forecast_rows()
        blank <- which(!is.finite(rows$days))
        if (length(blank)) pp_stop(sprintf("Enter the working days of %s.", if (length(blank) == nrow(rows)) "the periods" else
          paste(utils::head(rows$period[blank], 6L), collapse = ", ")))
        if (!nzchar(planning_unit())) pp_stop("Enter the planning quantity unit.")
        return(ap_prepare_periods(rows, "period", "demand", "days"))
      }
      data <- if (using_manual()) manual_periods() else imported()
      if (is.null(data)) pp_stop("Choose a planning file or enter the periods manually.")
      if (inherits(data, "error")) pp_stop(paste("Import failed.", conditionMessage(data)))
      columns <- if (using_manual()) names(data) else c(input$period_column, input$demand_column, input$days_column)
      if (length(columns) != 3L || any(!nzchar(columns))) pp_stop("Select the period, demand forecast and working time columns.")
      if (!all(nzchar(c(unit_text(input$demand_unit), unit_text(input$planning_unit), unit_text(input$days_unit))))) {
        pp_stop("Review the demand, planning quantity and working time units before previewing the periods.")
      }
      day_factor <- if (days_conversion()) number(input$days_factor, "the working time conversion", positive = TRUE) else 1
      demand_factor <- if (demand_conversion()) number(input$demand_factor, "the demand conversion", positive = TRUE) else 1
      # The mark the file was read with (detected or chosen); Excel cells are already numbers.
      decimal <- if (using_manual() || is_excel() || is.null(attr(data, "pp_decimal"))) "." else attr(data, "pp_decimal")
      # A text column of a worksheet becomes numbers once its wrong cell is corrected.
      if (!using_manual() && is_excel()) for (column in intersect(columns[2:3], names(data))) {
        values <- pp_edited_column(data[[column]], column, column %in% attr(data, "pp_unclear"))
        if (is.character(values) && pp_number_mark(values) == ",") values <- sub("^([+-]?[0-9]+),([0-9]+)$", "\\1.\\2", trimws(values))
        data[[column]] <- values
      }
      result <- ap_prepare_periods(data, columns[1], columns[2], columns[3], decimal, days_factor = day_factor)
      if (length(labels) == nrow(result) && !using_manual()) result$period <- labels
      result$demand <- result$demand * demand_factor
      if (any(!is.finite(result$demand))) pp_stop("The demand conversion produces values outside the numeric range.")
      result
    }
    periods <- shiny::reactive(named_periods(renamed()))
    k <- shiny::reactive({
      if (identical(input$productivity_mode, "historical")) {
        return(ap_productivity(input$past_production, input$past_workers, input$past_days))
      }
      number(input$productivity, "K", positive = TRUE)
    })
    output$productivity_summary <- shiny::renderText({
      if (identical(input$productivity_mode, "historical")) {
        result <- tryCatch(k(), error = function(e) NULL)
        if (!is.null(result)) sprintf("Calculated K = %.8g planning units per worker per day", result)
      }
    })
    bundle <- shiny::reactive({
      data <- periods()
      # Name every empty box at once instead of one at a time.
      blank <- function(field) {
        value <- input[[field]]
        !length(value) || is.na(value[1]) || !nzchar(trimws(value[1]))
      }
      boxes <- c(currency = "Cost currency", starting_workforce = "Starting workforce", starting_inventory = "Starting inventory",
        ending_inventory = "Ending inventory target",
        if (identical(input$productivity_mode, "historical")) c(past_production = "Historical production",
          past_workers = "Historical workforce", past_days = "Historical working days") else c(productivity = "K"),
        ap_cost_labels)
      empty <- boxes[vapply(names(boxes), blank, logical(1))]
      if (length(empty)) pp_stop(sprintf("Fill in %s: %s. Enter 0 for a cost that does not apply.",
        if (length(empty) == 1L) "this box" else sprintf("these %d boxes", length(empty)), paste(empty, collapse = ", ")))
      currency <- trimws(if (is.null(input$currency)) "" else input$currency)
      if (!nzchar(currency)) pp_stop("Enter the currency used for the cost inputs.")
      if (length(input$ending_mode) != 1L || !input$ending_mode %in% c("minimum", "exact")) {
        pp_stop("Select an ending inventory rule.")
      }
      costs <- vapply(names(ap_cost_labels), function(field) {
        number(input[[field]], tolower(ap_cost_labels[[field]]))
      }, numeric(1), USE.NAMES = TRUE)
      # A payroll per worker-day becomes a cost per unit of regular production: one worker makes K units a day.
      if (identical(input$regular_basis, "worker_day")) costs[["regular"]] <- costs[["regular"]] / k()
      list(periods = data, unit = planning_unit(), currency = currency, costs = costs,
        starting_workforce = number(input$starting_workforce, "starting workforce", whole = TRUE),
        starting_inventory = number(input$starting_inventory, "starting inventory"),
        ending_inventory = number(input$ending_inventory, "ending inventory"), ending_mode = input$ending_mode,
        k = k(), regular_basis = if (is.null(input$regular_basis)) "unit" else input$regular_basis,
        payroll = if (identical(input$regular_basis, "worker_day")) input$regular, forecast_revision = if (using_forecast()) transferred()$revision)
    })
    output$regular_note <- shiny::renderText({
      if (!identical(input$regular_basis, "worker_day")) return("")
      productivity <- tryCatch(k(), error = function(e) NULL)
      payroll <- input$regular
      if (is.null(productivity) || !is.numeric(payroll) || length(payroll) != 1L || !is.finite(payroll)) {
        return("Enter the payroll and K: the cost per planning unit is the payroll divided by K.")
      }
      sprintf(paste("Regular time cost per planning unit = %s / K (%s) = %s. Plans pay it on regular production,",
                    "which equals the workforce's capacity unless idle time is allowed in the LP."),
              format(payroll, digits = 8), format(productivity, digits = 8), format(payroll / productivity, digits = 8))
    })
    output$demand_status <- shiny::renderUI({
      state <- tryCatch(periods(), error = identity)
      if (inherits(state, "error")) return(shiny::div(class = "alert alert-info", conditionMessage(state)))
      shiny::div(class = "alert alert-success", sprintf("%d periods are ready.", nrow(state)))
    })
    output$status <- shiny::renderUI({
      state <- tryCatch(bundle(), error = identity)
      if (inherits(state, "error")) return(shiny::div(class = "alert alert-info", conditionMessage(state)))
      shiny::span(class = "pp-ready", shiny::icon("circle-check"), sprintf("Planning inputs ready for %d periods.", nrow(state$periods)))
    })
    output$period_preview <- DT::renderDT({
      reset_count()
      shiny::req(!using_forecast())
      data <- tryCatch(named_periods(shiny::isolate(renamed())), error = function(e) NULL)
      shiny::req(!is.null(data))
      names(data) <- c("Period", sprintf("Demand (%s)", unit_text(input$planning_unit)), "Working days")
      DT::datatable(data, rownames = FALSE, editable = list(target = "cell", disable = list(columns = 1:2)),
                    callback = pp_edit_callback(session$ns("period_preview")),
                    options = list(ordering = FALSE, pageLength = 12L, dom = "tip"))
    }, server = FALSE)
    shiny::observeEvent(input$period_preview_cell_edit, {
      shiny::req(!using_forecast())
      data <- tryCatch(periods(), error = function(e) NULL)
      edit <- input$period_preview_cell_edit
      shiny::req(!is.null(data), edit$col == 0L, edit$row >= 1L, edit$row <= nrow(data))
      name <- trimws(edit$value)
      if (!nzchar(name) || tolower(name) %in% tolower(data$period[-edit$row])) {
        shiny::showNotification("Enter a non-empty, unique period name.", type = "error")
        pp_show_cell(session, "period_preview", edit, data$period[edit$row])
        return()
      }
      data$period[edit$row] <- name
      renamed(data$period)
      # Periods typed by hand keep the names of their own table.
      pp_show_cell(session, "period_preview", edit, periods()$period[edit$row])
    }, priority = 5)
    review <- ap_method_review_server("methods", data_bundle = bundle, period_data = periods, reset = reset, example = example_loaded)
    ap_compare_server("compare", attr(review, "request"), reset = reset)
    bundle
  })
}
