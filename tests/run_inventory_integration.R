# Exercise the Inventory Planning Shiny module: live input changes, invalid
# inputs and recovery, CSV and Excel uploads, and downloads read back from disk.
local({
  script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L])
  app <- if (is.na(script)) getwd() else dirname(dirname(normalizePath(script)))
  for (file in list.files(file.path(app, "R"), pattern = "[.]R$", full.names = TRUE))
    sys.source(file, envir = environment())
  fixture <- function(name) file.path(app, "tests", "fixtures", name)
  upload <- function(name) {
    path <- fixture(name)
    data.frame(name = name, size = file.info(path)$size, type = "", datapath = path, stringsAsFactors = FALSE)
  }
  near <- function(x, y, tol = 1e-6) stopifnot(all(abs(x - y) <= tol * pmax(1, abs(y))))
  failed <- function(x) inherits(x, "error")
  html <- function(x) paste(as.character(x$html %||% x), collapse = "")

  defaults <- list(demand_unit = "year", lead_unit = "day", working_days = 250, display_unit = "day",
    item_source = "manual", demand = 1000, unit_cost = 10, order_cost = 10, holding_mode = "rate",
    holding_rate = 20, holding = 2, lead_time = 63.2, production = 2000, production_unit = "year",
    abc_source = "table", abc_table = "Item,Demand,Unit_cost\nZ,5,1\nX,8,10\nY,3,5", a_limit = 80, b_limit = 95,
    breaks = "Min_quantity,Unit_price\n1,10\n150,9.9\n500,9.8",
    nv_cost = 10, nv_price = 16, nv_salvage = 6, nv_penalty = 6, nv_start = 20, nv_dist = "discrete",
    nv_table_source = "table", nv_table = "Demand,Probability\n50,0.2\n100,0.5\n150,0.3", nv_mean = 100, nv_sd = 20)

  sent <- inv_forecast_demand(list(period = c("9", "10"), demand = c(100, 140), method = "Moving Average", calendar = "month"))
  stopifnot(sent$demand == 120, sent$unit == "month", grepl("from 100 to 140", sent$warning))
  sent <- inv_forecast_demand(list(period = "2026 Q1", demand = 50, method = "Winters' Method", calendar = "quarter"))
  stopifnot(sent$demand == 200, sent$unit == "year", grepl("only one period", sent$warning))
  sent <- inv_forecast_demand(list(period = c("9", "10"), demand = c(260, 260), method = "Moving Average", calendar = "period"))
  stopifnot(sent$demand == 260, is.na(sent$unit), sent$warning == "")

  shiny::testServer(inventory_server, {
    do.call(session$setInputs, defaults)

    # EOQ and reorder point with a lead time longer than the cycle.
    r <- eoq()
    stopifnot(r$q == 100, r$r == 253, r$on_order == 2, r$on_hand_trigger == 53)
    summary <- html(output$eoq_summary)
    stopifnot(grepl("Order 100 units when the inventory position falls to 253 units; this happens about every 25 working days.", summary, fixed = TRUE),
              grepl("2 earlier orders are still on the way", summary, fixed = TRUE))
    policy <- eoq_policy()
    stopifnot(policy$Value[policy$Measure == "On-hand stock when reordering"] == 53)

    # The same scenario entered per working day, week or month gives the same policy.
    session$setInputs(demand_unit = "day", demand = 4)
    stopifnot(eoq()$q == 100, eoq()$r == 253)
    session$setInputs(demand_unit = "week", demand = 1000 / 52, lead_unit = "week", lead_time = 0.2528 * 52)
    stopifnot(eoq()$q == 100, eoq()$r == 253, eoq()$on_order == 2)
    session$setInputs(demand_unit = "year", demand = 1000, lead_unit = "day", lead_time = 63.2)
    session$setInputs(holding_mode = "direct", holding = 2)
    stopifnot(eoq()$q == 100)
    session$setInputs(holding_mode = "rate")

    # Break -> old result and download disappear -> fix -> new result.
    session$setInputs(demand = -5)
    stopifnot(failed(eoq()), grepl("Demand cannot be negative", html(output$eoq_summary)),
              grepl("available once the inputs are valid", html(output$eoq_download_ui)))
    blocked <- tryCatch({ output$eoq_csv; FALSE }, error = function(e) TRUE)
    stopifnot(blocked)
    session$setInputs(demand = NA)
    stopifnot(grepl("Demand: enter a number", html(output$eoq_summary)))
    session$setInputs(order_cost = 9.9, demand = 1000)
    stopifnot(eoq()$q == 100); near(eoq()$costs[["relevant"]], 199); near(eoq()$optimal_costs[["relevant"]], 198.997487, 1e-8)
    session$setInputs(order_cost = 10)

    # Every plot and table renders for the current inputs.
    for (name in c("eoq_plot", "epq_plot", "discount_plot", "nv_plot", "abc_plot")) {
      stopifnot(grepl("^data:image/png", output[[name]]$src))
    }
    for (name in c("eoq_table", "epq_table", "discount_table", "nv_table_out", "abc_result", "inputs_used")) {
      stopifnot(nchar(paste(output[[name]], collapse = "")) > 100)
    }

    # Downloaded policy table equals the table on screen.
    path <- output$eoq_csv
    back <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
    stopifnot(identical(back$Measure, eoq_policy()$Measure), all(back$Item == "Manual item"), all(back$Method == "EOQ"))
    near(back$Value, eoq_policy()$Value, 1e-12)
    back_x <- readxl::read_excel(output$eoq_xlsx, sheet = "Policy")
    near(back_x$Value, eoq_policy()$Value, 1e-12)

    # EPQ: P <= lambda is rejected, then the corrected rate gives the lot size.
    session$setInputs(production = 1000)
    stopifnot(failed(epq()), grepl("P &lt;= lambda|P <= lambda", html(output$epq_summary)))
    session$setInputs(production = 900)
    stopifnot(failed(epq()))
    session$setInputs(production = 2000)
    stopifnot(epq()$q == 142); near(epq()$max_inventory, 71)
    stopifnot(grepl("Produce 142 units per run", html(output$epq_summary)), grepl("35.5 working days", html(output$epq_summary)))

    # All-units discount, including a row out of order and its correction.
    stopifnot(discount()$q == 150)
    near(discount()$total, 10115.166667, 1e-8)
    session$setInputs(breaks = "Min_quantity,Unit_price\n1,10\n150,9.9\n100,9.8")
    stopifnot(failed(discount()), grepl("row 3", html(output$discount_summary)))
    session$setInputs(breaks = "Min_quantity,Unit_price\n1,10\n150,9.9\n500,9.8\n1000,9.7")
    stopifnot(nrow(discount()$table) == 4, discount()$q == 150)
    back <- utils::read.csv(output$discount_csv, check.names = FALSE)
    stopifnot(back$Value[1] == 150)

    # Newsvendor: penalty and starting inventory changed separately.
    stopifnot(newsvendor()$order == 130); near(newsvendor()$expected_loss, 180)
    session$setInputs(nv_penalty = 0)
    at_zero <- newsvendor()
    session$setInputs(nv_penalty = NA_real_)
    stopifnot(identical(newsvendor()$order, at_zero$order), newsvendor()$penalty == 0)
    session$setInputs(nv_penalty = 0)
    near(newsvendor()$critical_ratio, 0.6); stopifnot(newsvendor()$order == 80); near(newsvendor()$expected_loss, 130)
    session$setInputs(nv_start = 120)
    stopifnot(newsvendor()$order == 0, grepl("Do not order", html(output$nv_summary)))
    session$setInputs(nv_start = 20, nv_penalty = 6, nv_dist = "normal")
    stopifnot(newsvendor()$order == 94); near(newsvendor()$expected_loss, 101.721401, 1e-8)
    stopifnot(grepl("^data:image/png", output$nv_plot$src),
              grepl("Order 94 more units before the selling period to start with 114 units", html(output$nv_summary), fixed = TRUE))
    session$setInputs(nv_salvage = 12)
    stopifnot(failed(newsvendor()), grepl("c - v must be positive", html(output$nv_summary)))
    session$setInputs(nv_salvage = 6, nv_dist = "discrete", nv_table_source = "file", nv_file = upload("newsvendor_demand.xlsx"))
    stopifnot(newsvendor()$order == 130) # frequencies 4/10/6 -> 0.2/0.5/0.3

    # ABC from the table: changing the limits reclassifies and changes the download.
    stopifnot(identical(abc()$table$class, c("A", "B", "C")))
    session$setInputs(a_limit = 95, b_limit = 99)
    stopifnot(identical(abc()$table$class, c("A", "A", "C")))
    back <- utils::read.csv(output$abc_csv, check.names = FALSE, colClasses = c(Item = "character"))
    stopifnot(identical(back$Class, c("A", "A", "C")), identical(back$Item, abc_table()$Item))
    near(back[["Annual $ volume"]], abc_table()[["Annual $ volume"]], 1e-12)
    session$setInputs(a_limit = 96, b_limit = 90)
    stopifnot(failed(abc()), grepl("0 &lt; A limit|0 < A limit", html(output$abc_summary)))
    session$setInputs(a_limit = 80, b_limit = 95)

    # Uploaded item list: CSV and Excel give the same items and results.
    session$setInputs(file = upload("inventory_items.csv"), abc_source = "file", item_source = "file",
      col_code = "Item_code", col_demand = "Demand", col_unit_cost = "Unit_cost", col_order_cost = "Ordering_cost",
      col_holding = "Holding_cost", col_production = "Production_rate", col_lead_time = "Lead_time")
    csv_items <- items()
    stopifnot(!failed(csv_items), identical(csv_items$code, c("007", "X", "Y", "Z")))
    csv_abc <- abc_table()
    session$setInputs(item = "2")
    s <- single()
    stopifnot(s$label == "X", s$D == 8, s$h == 2, all(s$used$Source[c(1, 3, 4, 5)] == "File"))
    # The boxes of values that the file gives for the selected item are hidden; the others stay.
    stopifnot(identical(output$supplied, "|demand|unit_cost|order_cost|holding|production|lead_time|"))
    session$setInputs(item = "3")
    stopifnot(single()$label == "Y", identical(output$supplied, "|demand|unit_cost|holding|lead_time|"))
    session$setInputs(item_source = "manual")
    stopifnot(identical(output$supplied, ""))
    session$setInputs(item_source = "file", item = "2")
    # The discount tab says that the item's own unit cost is replaced by the price table.
    stopifnot(grepl("unit cost c of the item (10) is not used on this tab", html(output$discount_summary), fixed = TRUE),
              !grepl("differs from every price", html(output$discount_summary), fixed = TRUE))
    session$setInputs(item = "4")
    stopifnot(grepl("differs from every price in the table: check that the price breaks belong to item Z", html(output$discount_summary), fixed = TRUE))
    session$setInputs(item = "2")
    session$setInputs(demand_unit = "day")
    # Item X: 8 per working day = 2000 per year, S 10, h 2 from the file, lead time 63.2 working days.
    stopifnot(eoq()$q == 142, eoq()$r == inv_ceiling(2000 * 63.2 / 250))
    all_items <- eoq_all()
    stopifnot(nrow(all_items) == 4, all(all_items$Status == "OK"), all_items$Q[all_items$Item == "X"] == 142,
              !grepl("no policy", html(output$eoq_all_problems), fixed = TRUE))
    # Item Y has no S in the file; with the S box cleared it gets no policy, and the count says so.
    session$setInputs(order_cost = NA)
    stopifnot(identical(eoq_all()$Status != "OK", c(FALSE, FALSE, TRUE, FALSE)),
              grepl("1 of 4 items have no policy", html(output$eoq_all_problems), fixed = TRUE))
    session$setInputs(order_cost = 10)
    back <- utils::read.csv(output$eoq_all_csv, check.names = FALSE, colClasses = c(Item = "character"))
    stopifnot(identical(back$Item, all_items$Item)); near(back$Q, all_items$Q)
    session$setInputs(demand_unit = "year")
    session$setInputs(file = upload("inventory_items.xlsx"), worksheet = "Items")
    xlsx_items <- items()
    stopifnot(!failed(xlsx_items), identical(xlsx_items$code, csv_items$code))
    near(xlsx_items$demand, csv_items$demand); near(xlsx_items$lead_time, csv_items$lead_time)
    stopifnot(identical(abc_table()$Item, csv_abc$Item)); near(abc_table()[["Annual $ volume"]], csv_abc[["Annual $ volume"]])

    # A required column left unmapped gives a clear message and blocks the download.
    session$setInputs(col_unit_cost = "")
    stopifnot(failed(abc()), grepl("Select the Unit cost column", html(output$abc_summary)),
              grepl("available once", html(output$abc_download_ui)))
    session$setInputs(col_unit_cost = "Unit_cost")
    stopifnot(!failed(abc()))
  })
  cat("PASS: Inventory Planning recalculates on every change, blocks stale downloads, recovers, and reads CSV and Excel item lists alike.\n")
  # Workbooks of the Excel test of January 2027. Each block starts with the finding it covers.
  excel_test <- function(name) {
    path <- file.path(app, "tests", "fixtures", "excel_findings", paste0(name, ".xlsx"))
    data.frame(name = basename(path), size = 1, type = "", datapath = path, stringsAsFactors = FALSE)
  }
  # The column boxes take the suggested columns, as they do in the browser.
  use_suggested_columns <- function(session, name, sheet = "Data") {
    guess <- inv_guess_columns(names(inv_read_items(excel_test(name)$datapath, "x.xlsx", sheet)))
    do.call(session$setInputs, stats::setNames(as.list(unlist(guess)), paste0("col_", names(guess))))
  }
  # B05: the production rate is not a product code, in any column order.
  guess <- function(...) { found <- inv_guess_columns(c(...)); unlist(found[nzchar(unlist(found))]) }
  columns <- c("Production_rate", "Item_code", "Demand", "Unit_cost")
  for (i in 1:4) stopifnot(identical(guess(columns[c(i:4, seq_len(i - 1L))]),
    c(code = "Item_code", production = "Production_rate", demand = "Demand", unit_cost = "Unit_cost")))
  stopifnot(identical(guess("Ordering cost", "Product", "Talep", "Birim maliyet", "Order quantity"),
              c(code = "Product", order_cost = "Ordering cost", demand = "Talep", unit_cost = "Birim maliyet")),
            identical(attr(inv_guess_columns(c("Item", "Demand", "Sales", "Cost")), "unclear"), list(demand = c("Demand", "Sales"))),
            !length(attr(inv_guess_columns(columns), "unclear")))
  shiny::testServer(inventory_server, {
    do.call(session$setInputs, defaults)
    session$setInputs(file = excel_test("itemsWrong"), abc_source = "file")
    use_suggested_columns(session, "itemsWrong")
    stopifnot(identical(items()$code, c("ABC", "XYZ")), identical(items()$production, c(100, 200)), abc()$table$item[1] == "XYZ")
    near(abc()$table$share_percent[1], 80 / 88 * 100)
  })
  cat("PASS B05 item codes and production rates keep their own columns.\n")
  # B07: an item without demand gets no order from the boxes, alone or in the table of all items.
  shiny::testServer(inventory_server, {
    do.call(session$setInputs, defaults)
    session$setInputs(holding_mode = "direct", holding = 2, lead_time = 0, item_source = "file", abc_source = "file", file = excel_test("split"))
    use_suggested_columns(session, "split", "Sheet1")
    session$setInputs(item = "2")
    message <- "Demand is empty in the file for item missing"
    stopifnot(failed(single()), failed(eoq()), failed(epq()), failed(discount()), grepl(message, conditionMessage(eoq()), fixed = TRUE),
      grepl(message, html(output$inputs_status), fixed = TRUE), grepl("available once", html(output$eoq_download_ui)),
      identical(eoq_all()$Status[1], "OK"), grepl(message, eoq_all()$Status[2], fixed = TRUE), is.na(eoq_all()$Q[2]),
      grepl("item missing", conditionMessage(abc()), fixed = TRUE), identical(output$supplied, "|demand|unit_cost|"))
    session$setInputs(item = "1")
    stopifnot(eoq()$q == eoq_all()$Q[1])
    session$setInputs(item = "2", edit_table_cell_edit = list(row = 2L, col = 1L, value = "1000"))
    stopifnot(eoq()$q == 100, eoq_all()$Q[2] == 100, single()$used$Source[1] == "File", single()$used$Source[3] == "Manual", !failed(abc()))
  })
  cat("PASS B07 a missing demand blocks one item until it is entered, with the same answer in both EOQ results.\n")
  # B08, B09: Newsvendor opens the worksheet with the demand table and reads the same headers as the file list.
  newsvendor_of <- function(name, ...) {
    result <- NULL
    shiny::testServer(inventory_server, {
      do.call(session$setInputs, utils::modifyList(defaults, list(nv_table_source = "file", nv_penalty = 0)))
      session$setInputs(nv_file = excel_test(name), ...)
      result <<- newsvendor()
    })
    result
  }
  for (name in c("nvTwo", "nvTr", "nvCount")) {
    stopifnot(identical(pp_library_inspect(excel_test(name)$datapath, paste0(name, ".xlsx")), "newsvendor"))
    at_zero <- newsvendor_of(name); with_penalty <- newsvendor_of(name, nv_penalty = 6)
    stopifnot(at_zero$target == 100, at_zero$order == 80, with_penalty$target == 150, with_penalty$order == 130)
  }
  stopifnot(identical(newsvendor_of("nvDistr", nv_penalty = 6)$order, newsvendor_of("nvCount", nv_penalty = 6)$order),
    pp_guess_use(data.frame(Period = 1:2, Demand = 1:2, Count = 1:2)) == "forecasting",
    pp_guess_use(data.frame(Period = 1:2, Demand = 1:2, `Customer count` = 1:2, check.names = FALSE)) == "forecasting",
    pp_guess_use(data.frame(Item = "A", Demand = 1, Unit_cost = 2, Order_frequency = 3)) == "inventory",
    identical(inv_demand_columns(c("Demand", "Prob.", "Count"))[1:3], list(demand = "Demand", probability = "Prob.", frequency = "Count")))
  shiny::testServer(inventory_server, {
    do.call(session$setInputs, utils::modifyList(defaults, list(nv_table_source = "file", nv_penalty = 0)))
    session$setInputs(nv_file = excel_test("nvTwo"))
    stopifnot(grepl("Notes", html(output$nv_worksheet_ui)), newsvendor()$order == 80)
    # An edit belongs to its worksheet, and the user's choice is used until the file changes.
    session$setInputs(nv_edit_table_cell_edit = list(row = 2L, col = 0L, value = "110"))
    stopifnot(newsvendor()$order == 90)
    session$setInputs(nv_worksheet = "Notes")
    stopifnot(grepl("needs a Demand column", conditionMessage(newsvendor())))
    session$setInputs(nv_worksheet = "Demand")
    stopifnot(newsvendor()$order == 90)
    session$setInputs(nv_file = excel_test("nvTr"))
    stopifnot(newsvendor()$order == 80)
  })
  cat("PASS B08, B09 Newsvendor finds its worksheet and reads Demand, Talep, Frequency, Frekans and Count.\n")
  # B10, B11, B22
  shiny::testServer(inventory_server, {
    do.call(session$setInputs, utils::modifyList(defaults, list(nv_table_source = "file", nv_penalty = 0)))
    session$setInputs(nv_file = excel_test("nvCount"))
    stopifnot(grepl("comes from the Count column", html(output$nv_summary)), is.null(nv_weights()$choices))
    session$setInputs(nv_file = excel_test("nvBoth"))
    stopifnot(grepl("different distributions. Choose", conditionMessage(newsvendor())), grepl("Which one should be used", html(output$nv_weight_ui)))
    choices <- unname(nv_weights()$choices)
    session$setInputs(nv_weight = choices[1])
    stopifnot(newsvendor()$order == 30, newsvendor()$source == "Probability")
    session$setInputs(nv_weight = choices[2])
    stopifnot(newsvendor()$order == 130, grepl("comes from the Frequency column", html(output$nv_summary)),
      downloads$nv$table()$Method[1] == "Newsvendor (Frequency column)")
    # The choice belongs to its file: the same workbook uploaded again asks again.
    again <- excel_test("nvBoth"); again$datapath <- tempfile(fileext = ".xlsx"); file.copy(excel_test("nvBoth")$datapath, again$datapath)
    session$setInputs(nv_file = again)
    stopifnot(inherits(newsvendor(), "error"))
    session$setInputs(nv_file = excel_test("nvZero"))
    stopifnot(grepl("sum", conditionMessage(newsvendor())))
  })
  big <- newsvendor_of("big", nv_start = 0)
  stopifnot(big$target == 1e9, big$order == 1e9, big$expected_loss == 1.2e9)
  near <- newsvendor_of("nvError", nv_price = 1e7, nv_cost = 10, nv_salvage = 6)
  stopifnot(near$target == 100, near$order == 80)
  cat("PASS B10, B11, B22 Conflicting columns ask for a choice, near-one sums and large numbers are exact.\n")
  # B21
  shiny::testServer(inventory_server, {
    do.call(session$setInputs, utils::modifyList(defaults, list(abc_source = "file")))
    for (name in c("itemsNum", "items")) {
      session$setInputs(file = excel_test(name))
      use_suggested_columns(session, name)
      stopifnot(identical(items()$code, if (name == "items") c("007", "008") else c("7", "8")),
        grepl("read as 7, 8", html(output$file_status)) == (name == "itemsNum"))
    }
  })
  cat("PASS B21 Text codes keep their zeros, numeric codes are shown with advice.\n")
  # Second check of January 2027: B23 to B25.
  for (name in c("Reorder_point", "Order_frequency", "Order_date", "Setup_time", "Holding_rate", "Production_cost_center", "Supplier_lead", "Tedarikci"))
    stopifnot(identical(names(guess("Item_code", "Demand", "Unit_cost", name)), c("code", "demand", "unit_cost")))
  for (name in c("Order cost", "Cost per order", "Setup cost ($)", "Sipariş maliyeti", "Sipariş verme maliyeti", "Setup"))
    stopifnot(guess("Item_code", "Demand", "Unit_cost", name)[["order_cost"]] == name)
  stopifnot(guess("Item", "Demand", "Cost", "Annual holding cost")[["holding"]] == "Annual holding cost",
    guess("Item", "Demand", "Cost", "Lead_days")[["lead_time"]] == "Lead_days", guess("Item", "Demand", "Cost", "Daily production")[["production"]] == "Daily production",
    !nzchar(inv_guess_columns(c("Item", "Order_quantity", "Total_cost"))$demand), !nzchar(inv_guess_columns(c("Item", "Demand", "Total_cost"))$unit_cost))
  shiny::testServer(inventory_server, {
    do.call(session$setInputs, utils::modifyList(defaults, list(order_cost = 10, holding_mode = "rate", holding_rate = 20, lead_time = 0, item_source = "file", abc_source = "file")))
    for (name in c("reorder", "frequency")) {
      session$setInputs(file = excel_test(name), item = "1")
      use_suggested_columns(session, name, "Sheet1")
      stopifnot(eoq()$q == 100, eoq_all()$S == 10, eoq_all()$Q == 100)
    }
    session$setInputs(file = excel_test("missingCode"), item = "2")
    use_suggested_columns(session, "missingCode", "Sheet1")
    stopifnot(grepl("code is empty in the file \\(row 2\\)", conditionMessage(eoq())), grepl("row 2", conditionMessage(abc())),
      identical(is.na(eoq_all()$Q), c(FALSE, TRUE)), grepl("code is empty", eoq_all()$Status[2]), grepl("no code, row 2", html(output$item_picker)))
    session$setInputs(item = "1")
    stopifnot(eoq()$q == 64)
    session$setInputs(file = excel_test("summaryCode"))
    use_suggested_columns(session, "summaryCode", "Sheet1")
    stopifnot(identical(items()$code, c("A", "SUM-123")), sum(abc()$table$volume %||% abc()$table[[grep("volume", names(abc()$table))[1]]]) == 2020)
  })
  cat("PASS B23, B24, B25 only cost columns give S, an item needs a code, SUM-123 is an item.\n")
})
