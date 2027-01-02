# Column names of uploaded files: every name here is built from parts, not taken from a list of known failures.
# meaning x language x word order x separator x upper and lower case x unit, with and without a misleading word.
# The rule: a column is used for the quantity that its name states. Under any other name the app asks for the column or
# names it on the page. A column is never used for something else without a word about it.
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L]))), "findings_helper.R"))
paths <- findings_app()

# ---------------------------------------------------------------- building names
latin <- function(text) { for (pair in strsplit(c("\u00e7c", "\u011fg", "\u0131i", "\u00f6o", "\u015fs", "\u00fcu"), "")) text <- gsub(pair[1L], pair[2L], text, fixed = TRUE); text }
upper_tr <- function(text) toupper(gsub("i", "\u0130", text, fixed = TRUE))
# The ways in which people write the same words as a header. short: the most different ones, for long lists of names.
spellings <- function(words, short = FALSE) {
  words <- strsplit(words, " ", fixed = TRUE)[[1L]]
  title <- paste0(toupper(substr(words, 1L, 1L)), substring(words, 2L))
  forms <- if (short) list(words, title, toupper(latin(words))) else
    list(words, title, toupper(words), if (!identical(latin(words), words)) upper_tr(words), latin(words), latin(title), toupper(latin(words)))
  unique(unlist(lapply(Filter(Negate(is.null), forms), function(form) vapply(if (short) c(" ", "_", "") else c(" ", "_", "-", ".", ""), function(separator) paste(form, collapse = separator), character(1)))))
}
# The quantities and their usual names. The names that a user would expect to be read come first in every test below.
names_of <- list(
  code = c("item code", "item", "product code", "sku", "\u00fcr\u00fcn kodu", "malzeme kodu"),
  demand = c("demand", "annual demand", "talep", "y\u0131ll\u0131k talep"),
  unit_cost = c("unit cost", "unit price", "birim maliyet", "birim fiyat"),
  order_cost = c("ordering cost", "order cost", "setup cost", "cost per order", "sipari\u015f maliyeti", "sipari\u015f verme maliyeti", "haz\u0131rl\u0131k maliyeti"),
  holding = c("holding cost", "carrying cost", "annual holding cost", "stok tutma maliyeti", "birim stok tutma maliyeti", "y\u0131ll\u0131k elde tutma maliyeti", "elde bulundurma maliyeti"),
  production = c("production rate", "\u00fcretim h\u0131z\u0131"),
  lead_time = c("lead time", "temin s\u00fcresi", "tedarik s\u00fcresi"))
# Words that turn a name into another quantity: Order cancellation cost is not the cost of an order.
misleading <- c("cancellation", "cancelled", "late", "penalty", "backorder", "lost", "total", "average error of", "maximum", "minimum", "target", "safety", "variance of",
  "growth of", "index of", "tax on", "discount on", "previous", "budget for", "count of", "date of", "supplier", "customer", "center", "share of", "return", "freight", "insurance", "overhead",
  "iptal", "ceza", "toplam", "gecikme", "eski", "iade", "nakliye", "sigorta", "indirim", "vergi", "tarihi", "say\u0131s\u0131", "oran\u0131", "pay\u0131", "standart sapma", "m\u00fc\u015fteri", "tedarik\u00e7i", "hedef", "b\u00fct\u00e7e")
mislead <- function(name) {
  words <- strsplit(name, " ", fixed = TRUE)[[1L]]
  between <- if (length(words) > 1L) paste(words[1L], misleading, paste(words[-1L], collapse = " "))
  c(paste(misleading, name), paste(name, misleading), between)
}
money <- c(" (USD)", "_USD", " [TL]", " ($)", " (\u20ac)", " (\u20ba)", " (US$)", "_EUR", " TL")
units_of <- list(code = character(), demand = c(" (units)", " (units/year)", " (units per year)", "_per_year", "/year", " per year (units)", " (D)", " (adet)", " (adet/y\u0131l)"), unit_cost = c(money, " ($/unit)", "_USD_per_unit", " (TL/adet)"),
  order_cost = c(money, " ($/order)", " per order ($)", " (USD per order)", " (TL/sipari\u015f)", "_per_setup", " K"), holding = c(money, " ($/unit/year)", " per unit per year", " per unit per year ($)", " (TL/adet/y\u0131l)", "_per_unit", " h"),
  production = c(" (units/year)", "_per_year", " (adet/y\u0131l)"), lead_time = c(" (days)", "_days", " (day)", " (working days)", " (g\u00fcn)", " (i\u015f g\u00fcn\u00fc)"))
# A unit that changes what the number means for this quantity.
changing <- list(demand = c(" (%)", " (thousands)", "_x1000", " (USD)", " ($)", " (\u20ac)", " (\u20ba)", " unit", "_year", " (last year)"),
  unit_cost = c(" (%)", " (per order)", " (total)", " (TL/sipari\u015f)", " (\u00a2)", " (\u00a5)", " (c/unit)", " unit", " 2"),
  order_cost = c(" (%)", " (per unit)", "_per_unit", " (per year)", "/unit", " (\u00a2)", " order", " (K$)", " (K TL)", " (thousands)"), holding = c(" (%)", " (per month)", " (% of cost)", " (total)", " (\u00a2)", " unit"),
  production = c(" (%)", " (USD)", " ($)", " unit"), lead_time = c(" (%)", " (USD)", " ($)"), code = character())

plain <- c(code = "Item_code", demand = "Demand", unit_cost = "Unit_cost", order_cost = "Ordering_cost", holding = "Holding_cost", production = "Production_rate", lead_time = "Lead_time")
# What the app does with a header in a file that has every other quantity under its plain name: the field that
# takes it, "ask" when the user has to choose, "" when it is not used.
taken_as <- function(header, field) {
  guess <- inv_guess_columns(unname(c(plain[names(plain) != field], header)))
  used <- names(guess)[vapply(guess, identical, logical(1), header)]
  if (length(used)) used else if (length(attr(guess, "unclear"))) "ask" else ""
}
report_names <- function(wrong, total) if (length(wrong)) stop(sprintf("%d of %d names, for example %s", length(wrong), total, paste(utils::head(wrong, 6L), collapse = "; ")), call. = FALSE)

# ---------------------------------------------------------------- item lists
for (field in names(names_of)) local({
  written <- unique(unlist(lapply(names_of[[field]], spellings)))
  short <- unique(unlist(lapply(names_of[[field]], spellings, short = TRUE)))
  written <- unique(c(written, paste0(rep(short, each = length(units_of[[field]])), units_of[[field]])))
  check(sprintf("the %s column is read under %d written forms of its names", field, length(written)), {
    got <- vapply(written, taken_as, character(1), field = field)
    report_names(sprintf("%s: '%s'", written[got != field], got[got != field]), length(written))
  })
})
for (field in names(names_of)) local({
  built <- unique(unlist(lapply(unlist(lapply(names_of[[field]], mislead)), spellings, short = TRUE)))
  built <- unique(c(built, paste0(rep(unique(unlist(lapply(names_of[[field]], spellings, short = TRUE))), each = length(changing[[field]])), changing[[field]])))
  check(sprintf("%d names with a misleading word or unit are never read as %s or as another quantity", length(built), field), {
    got <- vapply(built, taken_as, character(1), field = field)
    wrong <- !got %in% c("", "ask")
    report_names(sprintf("%s: %s", built[wrong], got[wrong]), length(built))
  })
})

# ---------------------------------------------------------------- the other sections, with the same rule
other <- list(
  planning = list(names = list(period = c("period", "month", "d\u00f6nem", "tarih"), demand = c("demand", "demand forecast", "talep", "talep tahmini"),
    days = c("working days", "days", "\u00e7al\u0131\u015fma g\u00fcn\u00fc")), plain = c(period = "Period", demand = "Demand", days = "Working_days"),
    read = function(headers) as.list(ap_guess_columns(as.data.frame(stats::setNames(lapply(headers, function(x) 1), headers), check.names = FALSE)))),
  newsvendor = list(names = list(demand = c("demand", "talep"), probability = c("probability", "olas\u0131l\u0131k"), frequency = c("frequency", "frekans")),
    plain = c(demand = "Demand", probability = "Probability", frequency = "Frequency"),
    # This section has no boxes to choose a column. Another name can be used, but the page then says how it is read.
    read = function(headers) { found <- inv_demand_columns(headers); lapply(found[1:3], intersect, found$known) }),
  forecasting = list(names = list(demand = c("demand", "talep", "sales", "sat\u0131\u015f")), plain = c(demand = "Demand"),
    read = function(headers) list(demand = pp_demand_column(stats::setNames(as.list(seq_along(headers)), headers)))))
for (section in names(other)) local({
  rule <- other[[section]]
  for (field in names(rule$names)) {
    taken <- function(header) {
      found <- rule$read(unname(c(rule$plain[names(rule$plain) != field], header)))
      used <- names(found)[vapply(found, function(columns) header %in% columns, logical(1))]
      if (length(used)) used else ""
    }
    written <- unique(unlist(lapply(rule$names[[field]], spellings)))
    check(sprintf("%s: the %s column is read under %d written forms", section, field, length(written)), {
      got <- vapply(written, taken, character(1))
      report_names(sprintf("%s: '%s'", written[got != field], got[got != field]), length(written))
    })
    built <- unlist(lapply(rule$names[[field]], mislead))
    # The number of working days is the same quantity as the working days.
    if (field == "days") built <- setdiff(built, "\u00e7al\u0131\u015fma g\u00fcn\u00fc say\u0131s\u0131")
    built <- unique(unlist(lapply(built, spellings, short = TRUE)))
    check(sprintf("%s: %d names with a misleading word are never read as %s", section, length(built), field), {
      got <- vapply(built, taken, character(1))
      report_names(sprintf("%s: %s", built[nzchar(got)], got[nzchar(got)]), length(built))
    })
  }
})
check("site costs: the page says how a fixed or variable cost with a misleading word is read", {
  read <- function(fixed, variable) tryCatch({
    data <- stats::setNames(data.frame(c("A", "B"), 1:2, 3:4), c("Site", fixed, variable))
    if (!"site_costs" %in% facility_fits(data)) return("not read")
    ordered <- facility_order_columns(data, facility_location_tables$costs)
    attr(ordered, "read_as") %||% names(ordered)
  }, error = conditionMessage)
  used <- c("Site", "Fixed", "Variable")
  for (name in c(spellings("fixed cost"), "Fixed cost (F)", "Fixed cost ($/year)")) same(read(name, "Variable"), used)
  for (name in c(spellings("variable cost"), "Variable cost (V)", "Variable cost ($/unit)", "Variable cost per unit ($)", "Variable cost per piece")) same(read("Fixed", name), used)
  built <- unlist(lapply(unlist(lapply(c("fixed cost", "variable cost"), mislead)), spellings, short = TRUE))
  wrong <- vapply(built, function(name) {
    answer <- if (grepl("fixed", name, ignore.case = TRUE)) read(name, "Variable") else read("Fixed", name)
    length(answer) != 1L || !(answer == "not read" || grepl(name, answer, fixed = TRUE))
  }, logical(1))
  report_names(built[wrong], length(built))
})

# ---------------------------------------------------------------- several columns, and the results on the page
check("two columns that fit the same quantity give a question for every pair of names", {
  pairs <- 0L; wrong <- character()
  for (field in setdiff(names(names_of), "code")) for (pair in utils::combn(names_of[[field]], 2L, simplify = FALSE)) {
    guess <- inv_guess_columns(unname(c(pair, plain[names(plain) != field]))); pairs <- pairs + 1L
    if (!identical(guess[[field]], "?") || !setequal(attr(guess, "unclear")[[field]], pair)) wrong <- c(wrong, paste(pair, collapse = " + "))
  }
  report_names(wrong, pairs)
})

pp_chart_server <- function(...) invisible(NULL)
page <- list(demand_unit = "year", lead_unit = "day", production_unit = "year", working_days = 250, display_unit = "day", item_source = "file", abc_source = "file", demand = 77,
  unit_cost = 7, order_cost = 10, holding_mode = "direct", holding_rate = 20, holding = 2, lead_time = 5, production = 9000, method = "eoq", a_limit = 80, b_limit = 95)
# The page with one item of a file: demand 1000, c 10 and the columns in `extra`. The suggested columns are sent back, as the browser does.
with_item <- function(headers, values, code, ...) {
  code <- substitute(code); caller <- parent.frame()
  path <- csv_file(paste(c("Item_code", headers), collapse = ";"), paste(c("A1", values), collapse = ";"), name = "items.csv")
  shiny::testServer(inventory_server, {
    do.call(session$setInputs, utils::modifyList(page, list(...)))
    session$setInputs(file = upload_file(path), item = "1")
    guess <- inv_guess_columns(names(file_items()))
    do.call(session$setInputs, stats::setNames(as.list(unlist(guess)), paste0("col_", names(guess))))
    run_inside(code, caller, environment())
  })
}
check("the result uses the column or names it as not used: 1000 units, S 40 in the file, S 10 on the page", {
  q <- function(S) ceiling(sqrt(2 * 1000 * S / 2))
  read <- c("Ordering_cost", "ORDERINGCOST_USD", "ORDERINGCOST", "Setup cost ($)", "S\u0130PAR\u0130\u015e MAL\u0130YET\u0130", "Sipari\u015f verme maliyeti [TL]", "cost-per-order")
  not <- c("Sipari\u015f \u0130ptal Bedeli", "Order cancellation cost", "Backorder_cost", "Total_ordering_cost", "Ordering_cost_per_unit", "Ordering cost (%)", "Late order cost", "Reorder_point", "Sipari\u015f bedeli fark\u0131")
  for (name in c(read, not)) with_item(c("Demand", "Unit_cost", name), c(1000, 10, 40), {
    same(eoq()$q, q(if (name %in% read) 40 else 10)); same(eoq_all()$Q, eoq()$q); same(utils::read.csv(output$eoq_all_csv)$S, if (name %in% read) 40 else 10)
    if (name %in% not) has(output$file_status$html, paste("Not used from the file:", name)) else lacks(output$file_status$html, "Not used")
    # The user's own choice is always possible.
    session$setInputs(col_order_cost = name); same(eoq()$q, q(40)); lacks(output$file_status$html, "Not used")
  })
})
check("a needed column without a known name stops every result until the user chooses it", {
  for (name in c("Cancelled demand", "Talep iptali", "Demand (%)", "Demand index")) with_item(c(name, "Unit_cost"), c(1000, 10), {
    has(output$file_status$html, "Select the Demand column"); same(inherits(eoq(), "error"), TRUE); same(inherits(abc(), "error"), TRUE)
    session$setInputs(col_demand = name); same(eoq()$q, 100); same(abc()$total_volume, 10000)
  })
})
check("a time unit in a name has to agree with the unit on the page, in every method", {
  units <- list(day = c("Daily demand", "G\u00fcnl\u00fck talep", "Demand_per_day"), week = c("Weekly_demand", "HAFTALIK TALEP", "demandperweek"), month = c("Monthly demand", "monthlydemand", "Ayl\u0131k_talep", "Demand (units per month)"),
    year = c("Annual demand", "Y\u0131ll\u0131k talep", "Yearly_demand"))
  year <- c(day = 250, week = 52, month = 12, year = 1)
  for (stated in names(units)) for (name in units[[stated]]) with_item(c(name, "Unit_cost"), c(100, 10), {
    for (unit in names(year)) {
      session$setInputs(demand_unit = unit)
      if (unit == stated) { same(eoq()$demand, 100 * year[[unit]]); same(abc()$total_volume, 1000 * year[[unit]]); same(eoq_all()$`Annual demand`, 100 * year[[unit]]) }
      else for (result in list(eoq(), abc())) has(message_of(stop(result)), paste("states the time unit", stated))
    }
  })
  for (name in c("Lead_time_weeks", "Lead time (weeks)", "LeadTimeWeeks", "leadtimeweeks", "Temin s\u00fcresi (hafta)")) with_item(c("Demand", "Unit_cost", name), c(1000, 10, 2), {
    has(message_of(stop(eoq())), "states the time unit week"); has(eoq_all()$Status, "states the time unit week")
    session$setInputs(lead_unit = "week"); same(eoq()$r_raw, 1000 * 2 / 52); same(eoq_all()$R, eoq()$r)
    session$setInputs(lead_unit = "day", method = "discount"); same(inherits(single(), "error"), FALSE) # The lead time is not used there.
  })
  with_item(c("Demand", "Unit_cost", "Daily production"), c(1000, 10, 8), {
    has(message_of(stop(epq())), "states the time unit day"); session$setInputs(production_unit = "day"); same(epq()$production, 2000)
  }, method = "epq")
})

# ---------------------------------------------------------------- what the page says when it does not use a column
check("every unused column is named, however many there are and also next to an open question", {
  extra <- c("Description", "Category", "Supplier", "Warehouse", "Shelf", "Notes", "Colour", "Height", "Setup cost per run")
  for (n in c(1L, 6L, 9L)) for (question in list(character(), c("Lead time (days)", "Lead time (weeks)"))) {
    unused <- utils::tail(extra, n)
    with_item(c(unused, "Demand", "Unit_cost", question), c(rep(5, n), 1000, 10, rep(3, length(question))), {
      session$setInputs(production = 2000); same(epq()$setup, 10)
      for (name in unused) has(output$file_status$html, name)
      has(output$file_status$html, "Not used from the file"); if (length(question)) has(output$file_status$html, "Choose one under")
    }, method = "epq")
  }
})
check("a column that the user chose is used, and the page says how its time is read", {
  for (name in c("Demand last 12 months", "Son 12 ay talep", "Avg monthly demand (last year)", "Demand (units/wk)", "Demand/mo")) with_item(c(name, "Unit_cost"), c(1000, 10), {
    session$setInputs(col_demand = name); same(eoq()$q, 100); has(output$file_status$html, paste("The column", name, "is read with the time unit year"))
    same(eoq_all()$Q, 100); same(eoq_all()$Status, "OK")
    session$setInputs(demand_unit = "month"); same(eoq()$demand, 12000)
  })
})
check("newsvendor: the page says how another name is read and which columns are not used", {
  page_nv <- list(nv_cost = 10, nv_price = 16, nv_salvage = 6, nv_penalty = 0, nv_start = 20, nv_dist = "discrete", nv_table_source = "file", method = "newsvendor")
  table_of <- function(headers, ...) { columns <- list(...); csv_file(paste(headers, collapse = ";"), do.call(paste, c(columns, sep = ";"))) }
  shiny::testServer(inventory_server, {
    do.call(session$setInputs, page_nv)
    for (names in list(c("Talep (adet)", "Olas\u0131l\u0131k"), c("Demand", "Prob."), c("Demand (units)", "Frequency"), c("Demand (copies)", "Probability P(D)"), c("Daily demand", "Relative frequency"), c("Lost demand", "Probability"))) {
      session$setInputs(nv_file = upload_file(table_of(names, c(50, 100, 150), c(0.2, 0.5, 0.3)))); same(newsvendor()$order, 80); lacks(output$nv_summary$html, "Not used")
      for (name in names) (if (name %in% c("Demand (copies)", "Probability P(D)", "Daily demand", "Relative frequency", "Lost demand")) has else lacks)(output$nv_summary$html, paste("The column", name, "is read as"))
    }
    session$setInputs(nv_file = upload_file(table_of(c("Demand", "Frequency", "Relative frequency"), c(50, 100, 150), c(20, 50, 30), c(0.2, 0.5, 0.3))))
    same(newsvendor()$order, 80); has(output$nv_summary$html, "Not used from the file: Relative frequency")
    session$setInputs(nv_file = upload_file(table_of(c("Units", "Probability"), c(50, 100, 150), c(0.2, 0.5, 0.3))))
    has(message_of(stop(newsvendor())), "needs a Demand column (found: Units, Probability)")
  })
})

# ---------------------------------------------------------------- planning, series and site costs on the page
check("planning: columns that differ only in their brackets are left to the user", {
  labels <- c("min", "max", "D", "H", "A", "units", "pcs", "USD", "$", "units/month", "most likely", "2025")
  for (name in c("Demand", "Talep", "Working days")) for (pair in utils::combn(labels, 2L, simplify = FALSE)) {
    headers <- c("Month", if (name == "Working days") "Demand" else "Working days", sprintf("%s (%s)", name, pair))
    guess <- ap_guess_columns(stats::setNames(data.frame("Jan", 1, 2, 3), headers))
    same(unname(guess), c("Month", if (name == "Working days") c("Demand", "") else c("", "Working days")))
  }
})
planning <- function(headers, code, seen = new.env()) {
  code <- substitute(code); caller <- parent.frame()
  path <- csv_file(paste(headers, collapse = ","), "Jan,1280,160", "Feb,640,192", "Mar,900,144", name = "plan.csv")
  shiny::testServer(aggregate_planning_server, {
    session$setInputs(source = "file", separator = "auto", decimal = "auto", demand_unit = "units", planning_unit = "units", days_unit = "days", file = upload_file(path))
    session$setInputs(period_column = headers[1L], demand_column = headers[2L], days_column = headers[3L]); session$setInputs(days_unit = seen$days_unit %||% "days")
    run_inside(code, caller, environment())
  }, session = recording_session(seen))
}
check("planning: hours are never used as days, also in a column that the user chose", {
  for (name in c("Working hours", "Available hours", "Working hrs/day", "Working time (hours/month)", "\u00c7al\u0131\u015fma saati", "Kapasite (saat)")) planning(c("Month", "Demand", name), {
    same(input$days_unit, "hours"); has(message_of(periods()), "Enter a positive number for the working time conversion")
    session$setInputs(days_factor = 0.125); same(periods()$days, c(20, 24, 18))
  })
  for (name in c("Working time", "\u00c7al\u0131\u015fma s\u00fcresi", "Capacity")) planning(c("Month", "Demand", name), has(message_of(periods()), "working time units"))
  for (name in c("Working days", "Working days (planned)", "Working days (days/month)", "Net \u00e7al\u0131\u015fma g\u00fcn\u00fc")) planning(c("Month", "Demand", name), { same(input$days_unit, "days"); same(periods()$days, c(160, 192, 144)) })
})
check("planning: Take working days from the file uses the chosen column and its conversion", {
  take <- function(name, factor, want) planning(c("Month", "Demand", name), {
    session$setInputs(days_factor = factor); rows <- data.frame(period = c("Apr", "May"), demand = c(5, 6), days = NA_real_); forecast_rows(rows)
    session$setInputs(source = "forecast", days_from_file = 1L); same(forecast_rows()$days, want)
  })
  take("Working days (planned)", NA_real_, c(160, 192)); take("Working hours", 0.125, c(20, 24))
  for (name in c("Working hours", "Working time")) take(name, NA_real_, c(NA_real_, NA_real_))
})
check("planning: a rate per day or week is never read as the demand or the days of a period", {
  for (name in c("Demand per day", "Demand/day", "Demand (units/day)", "Demand per month", "G\u00fcnl\u00fck talep")) same(ap_guess_columns(stats::setNames(data.frame("Jan", 1, 2), c("Month", name, "Working days")))[["demand"]], "")
  for (name in c("Working days per week", "Work days/week", "\u0130\u015f g\u00fcn\u00fc/hafta", "Hours per day")) same(ap_guess_columns(stats::setNames(data.frame("Jan", 1, 2), c("Month", "Demand", name)))[["days"]], "")
})
series_of <- function(path) {
  seen <- new.env()
  shiny::testServer(data_management_server, { session$setInputs(target = "Demand", period_column = "Period", time_unit = "period", separator = "auto", decimal = "auto", file = upload_file(path)) },
    session = recording_session(seen))
  seen$target
}
check("forecasting: a series is suggested only by its name or when it is the only column next to the periods", {
  rows <- function(...) csv_file(..., name = "series.csv")
  same(series_of(rows("Month,Orders", "Jan,100", "Feb,110", "Mar,120")), "Orders")
  same(series_of(rows("Day,Cars", "1,100", "2,110", "3,120")), "Cars")
  same(series_of(rows("Month,Total demand,Daily demand", "Jan,900,41", "Feb,700,39", "Mar,800,38")), "")
  for (other in c("Sales ($)", "Demand (\u20ac)", "Price", "Value", "Cars")) for (name in c("Sales (kg)", "Orders", "Demand")) {
    known <- intersect(c(name, other), c("Demand", "Cars"))
    for (head in c("Month", "Day")) same(series_of(rows(paste(head, name, other, sep = ","), "1,100,5", "2,110,5", "3,120,6")), if (length(known) == 1L) known else "")
  }
  same(series_of(rows("Month,Orders,Price", "Jan,100 units,5", "Feb,110 units,5", "Mar,120 units,6")), "")
})
check("a worksheet is not skipped because one of its names is not known", {
  first <- function(use, ...) { book <- tempfile(fileext = ".xlsx"); sheets <- list(...); writexl::write_xlsx(sheets, book); pp_pick_sheet(book, "book.xlsx", names(sheets), use) }
  table_of <- function(headers, ...) stats::setNames(data.frame(...), headers)
  items <- function(...) table_of(c(...), c("A", "B"), c(1000, 4000), c(10, 20)); months <- function(...) table_of(c("Month", ...), month.abb, 101:112)
  for (name in c("Units sold", "Passengers", "Demand (kg)")) same(first("forecasting", Data = months(name), Summary = table_of(c("Year", "Sales"), 2023:2026, 1:4)), "Data")
  same(first("forecasting", Parameters = table_of(c("Item", "Value"), c("Hiring", "Firing"), c(500, 900)), Series = months("Demand")), "Series")
  for (name in c("Purchase cost", "Item cost", "Unit cost")) same(first("forecasting", Items = items("Item", "Annual demand", name), History = months("Demand")), "History")
  same(first("inventory", Demand = months("Demand"), Q1 = items("Item number", "Annual usage ($)", "List price"), Q2 = items("Item", "Demand", "Unit cost")), "Q1")
  same(first("newsvendor", Costs = table_of(c("Cost", "Value"), c("c", "p"), c(10, 16)), Q1 = table_of(c("Demand (copies)", "Probability"), 1:2, c(0.5, 0.5)), Q2 = table_of(c("Demand", "Probability"), 1:2, c(0.5, 0.5))), "Q1")
  same(first("aggregate", Q1 = table_of(c("Month", "Demand (barrels)", "Working days"), 1:2, 3:4, 20:21), Q2 = table_of(c("Month", "Demand", "Working days"), 1:2, 3:4, 20:21)), "Q1")
})
check("repeated column names of a worksheet give a question, whatever letters their columns have", {
  for (pair in list(c("Demand (B)", "Demand (D)"), c("Unit cost (C)", "Unit cost (E)"), c("Holding cost (F)", "Holding cost (H)"), c("Ordering cost (K)", "Ordering cost (S)")))
    same(sum(unlist(inv_guess_columns(c("Item", pair))) == "?"), 1L)
  same(inv_demand_columns(c("Demand (B)", "Probability", "Demand (D)"))$demand, c("Demand (B)", "Demand (D)"))
})
check("site costs: another name is loaded with a note, and two costs of one kind are refused", {
  read <- function(headers, tables) facility_read_file(csv_file(paste(headers, collapse = ";"), "A;20000;10;1", "B;60000;2;8", name = "costs.csv"), "costs.csv", tables)
  for (name in c("Fixed cost saving", "Fixed cost per month")) { got <- read(c("Site", name, "Variable cost", "Note"), facility_location_tables); same(names(got), "costs"); same(attr(got, "read_as"), pp_read_as(name, "Fixed")) }
  same(length(attr(read(c("Site", "Fixed cost ($)", "Variable cost per unit ($)", "Note"), facility_location_tables), "read_as")), 0L)
  has(attr(read(c("Site", "Fixed cost", "Variable cost", "Variable transport cost"), facility_location_tables), "rejected"), "Variable appears more than once")
  for (name in c("Fixed cost saving", "Fixed cost (F)")) { got <- read(c("Site", name, "Variable cost", "Note"), facility_layout_tables); same(length(got), 0L); has(attr(got, "rejected"), "belong to Facility Location") }
})
findings_finish()
