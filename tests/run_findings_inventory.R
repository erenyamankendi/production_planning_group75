# Inventory planning: B27, B28, B29, B53, and the guided check of B55.
source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1L]))), "findings_helper.R"))
paths <- findings_app()
# The charts are checked in the browser. Without them every change of an input takes a fraction of the time here.
pp_chart_server <- function(...) invisible(NULL)
base_items <- data.frame(Item_code = "007", Demand = 1000, Unit_cost = 10)
excel <- function(data, name = "items.xlsx") { folder <- tempfile("findings-"); dir.create(folder); path <- file.path(folder, name); writexl::write_xlsx(data, path); path }
csv <- function(data, name = "items.csv") { folder <- tempfile("findings-"); dir.create(folder); path <- file.path(folder, name); utils::write.csv(data, path, row.names = FALSE); path }
suggested <- function(...) inv_guess_columns(c(...))$order_cost
defaults <- list(demand_unit = "year", lead_unit = "day", working_days = 250, display_unit = "day", item_source = "manual", demand = 1000,
  unit_cost = 10, order_cost = 10, holding_mode = "direct", holding_rate = 20, holding = 2, lead_time = 0, production = 2000, production_unit = "year",
  abc_source = "table", abc_table = "Item,Demand,Unit_cost\nZ,5,1\nX,8,10\nY,3,5", a_limit = 80, b_limit = 95, breaks = "Min_quantity,Unit_price\n1,10\n150,9.9\n500,9.8",
  nv_cost = 10, nv_price = 16, nv_salvage = 6, nv_penalty = 0, nv_start = 20, nv_dist = "discrete", nv_table_source = "file",
  nv_table = "Demand,Probability\n50,0.2\n100,0.5\n150,0.3", nv_mean = 100, nv_sd = 20, method = "eoq")
# Runs the inventory section and sends the suggested columns back, as the browser does.
inventory <- function(code, ...) {
  code <- substitute(code); caller <- parent.frame()
  shiny::testServer(inventory_server, {
    do.call(session$setInputs, utils::modifyList(defaults, list(...)))
    use_file <- function(path) {
      session$setInputs(file = upload_file(path), item_source = "file", abc_source = "file", item = "1")
      guess <- inv_guess_columns(names(file_items()))
      do.call(session$setInputs, stats::setNames(as.list(unlist(guess)), paste0("col_", names(guess))))
    }
    run_inside(code, caller, environment())
  })
}

# ---------------------------------------------------------------- B27
check("B27 a backorder or total ordering cost is not used as S: Q stays 100 in every result", {
  for (extra in list(data.frame(Backorder_cost = 75), data.frame(Total_ordering_cost = 100))) for (write in c(excel, csv)) inventory({
    use_file(write(cbind(base_items, extra)))
    same(mapping()$order_cost, ""); same(eoq()$q, 100); same(eoq()$order_cost %||% 10, 10); same(eoq_all()$Q, 100); same(eoq_all()$S, 10)
    same(items()$code, "007"); same(abc()$table$item, "007")
    same(utils::read.csv(output$eoq_csv)$Value[2L], 100); same(utils::read.csv(output$eoq_all_csv)$Q, 100)
  })
})
check("B27 a right cost column beside the wrong one is used", {
  for (columns in list(c("Backorder_cost", "Ordering_cost"), c("Ordering_cost", "Total_ordering_cost"))) inventory({
    extra <- stats::setNames(data.frame(75, 40), columns); extra$Ordering_cost <- 40
    use_file(excel(cbind(base_items, extra)))
    same(mapping()$order_cost, "Ordering_cost"); same(eoq()$q, 200); same(eoq_all()$Q, 200); lacks(output$file_status$html, "can come from")
  })
})
check("B27 names that mean a cost per order, in any order, case and separator", {
  for (name in c("Ordering_cost", "Setup_cost", "Cost per order", "Sipari\u015f verme maliyeti", "ORDERING COST", "ordering-cost", "OrderingCost",
                 "orderingcost", "CostPerOrder", "COSTPERORDER", "S\u0130PAR\u0130\u015e VERME MAL\u0130YET\u0130", "Setup cost ($)", "Haz\u0131rl\u0131k maliyeti")) {
    same(suggested("Item", "Demand", "Unit_cost", name), name); same(suggested(name, "Unit_cost", "Demand", "Item"), name)
  }
  for (name in c("Reorder_point", "Order_frequency", "Backorder cost", "BACKORDER_COST", "Back order cost", "BackorderCost", "backordercost", "Annual total ordering cost",
                 "Total_ordering_cost", "totalorderingcost", "TotalOrderingCost", "Ordering cost rate", "Order cost (%)", "Ordering_cost (per year)", "Shortage cost per order", "Lost order cost",
                 "Y\u0131ll\u0131k sipari\u015f maliyeti", "Toplam sipari\u015f maliyeti", "Order_date", "Recorder_cost", "Setup_time")) {
    same(suggested("Item", "Demand", "Unit_cost", name), ""); same(suggested(name, "Unit_cost", "Demand", "Item"), "")
  }
  # Neither does a shortage cost stand for the unit cost, nor a yearly total for h.
  same(inv_guess_columns(c("Item", "Demand", "Shortage_cost"))$unit_cost, ""); same(inv_guess_columns(c("Item", "Demand", "Unit_cost", "Total holding cost"))$holding, "")
})
check("B27 two cost columns give a question, no result before the answer, and the user's choice stays", {
  inventory({
    use_file(excel(cbind(base_items, Ordering_cost = 40, Setup_cost = 10)))
    has(output$file_status$html, "can come from the columns Ordering_cost, Setup_cost"); has(message_of(stop(eoq())), "Choose one under Which columns"); same(is.na(eoq_all()$Q), TRUE)
    session$setInputs(col_order_cost = "Ordering_cost"); same(eoq()$q, 200)
    session$setInputs(col_order_cost = "Setup_cost"); same(eoq()$q, 100); lacks(output$file_status$html, "can come from")
    session$setInputs(edit_table_cell_edit = list(row = 1L, col = 1L, value = "4000")); same(mapping()$order_cost, "Setup_cost"); same(eoq()$q, 200); same(eoq_all()$Q, 200)
  })
})

# ---------------------------------------------------------------- B28
distribution <- function(...) { data <- data.frame(..., check.names = FALSE); data }
check("B28 a discount is not a frequency: no suggestion, no result, no download", {
  data <- distribution(Demand = c(50, 150), Discount = c(0.01, 0.09))
  for (path in c(excel(data, "discount.xlsx"), csv(data, "discount.csv"))) {
    if (identical(pp_library_inspect(path, basename(path)), "newsvendor")) stop("Newsvendor is suggested")
    inventory({
      session$setInputs(nv_file = upload_file(path))
      has(conditionMessage(newsvendor()), "needs a Probability (or Frequency) column"); has(output$nv_summary$html, "Probability (or Frequency)")
      has(output$nv_download_ui$html, "available once"); has(message_of(output$nv_csv), "Probability")
      # A valid file first and then this one: nothing of the earlier result stays.
      session$setInputs(nv_file = upload_file(excel(distribution(Demand = c(50, 150), Frequency = c(6, 4))))); same(newsvendor()$order, 30)
      session$setInputs(nv_file = upload_file(path)); same(inherits(newsvendor(), "error"), TRUE)
    })
  }
})
check("B28 weight columns are found by their own word", {
  for (name in c("Discount", "Account", "Discount_rate", "Discounted_price", "ACCOUNT NO", "DiscountRate")) {
    columns <- inv_demand_columns(c("Demand", name)); same(length(c(columns$probability, columns$frequency)), 0L); same(columns$likely, FALSE); same(columns$exact, FALSE)
  }
  for (name in c("Count", "Frequency", "Frekans", "FREQUENCY", "Customer count", "CustomerCount", "Order_frequency")) same(inv_demand_columns(c("Talep", name))$frequency, name)
  for (name in c("Probability", "Olas\u0131l\u0131k", "OLASILIK", "Prob.", "Probability (%)")) same(inv_demand_columns(c("Talep", name))$probability, name)
  same(inv_demand_columns(c("Talep", "Count"))$demand, "Talep")
  same(pp_guess_use(data.frame(Period = 1:2, Demand = 1:2, Count = 1:2)), "forecasting")
  same(pp_guess_use(data.frame(Talep = 1:2, Count = 1:2)), "newsvendor")
})

# ---------------------------------------------------------------- B29
both <- function(demand, probability, frequency) distribution(Demand = demand, Probability = probability, Frequency = frequency)
choose <- function(session, weights, column) session$setInputs(nv_weight = unname(weights$choices[column]))
check("B29 close distributions with different targets ask, and both answers are used everywhere", {
  data <- both(c(50, 150), c(0.601, 0.399), c(596, 404))
  for (path in c(excel(data), csv(data))) inventory({
    session$setInputs(nv_file = upload_file(path))
    has(conditionMessage(newsvendor()), "Choose the one to use"); has(output$nv_weight_ui$html, "Which one should be used"); has(output$nv_download_ui$html, "available once")
    choose(session, nv_weights(), "Probability"); same(newsvendor()$order, 30); same(newsvendor()$target, 50)
    has(output$nv_summary$html, "comes from the Probability column"); same(utils::read.csv(output$nv_csv)$Value[8L - 1L], 30)
    choose(session, nv_weights(), "Frequency"); same(newsvendor()$order, 130); same(newsvendor()$target, 150)
    table <- utils::read.csv(output$nv_csv); same(table$Method[1L], "Newsvendor (Frequency column)"); same(table$Value[table$Measure == "Units to order"], 130)
  })
})
check("B29 equal distributions do not ask, whatever the order of rows and repeats", {
  cases <- list(both(c(50, 150), c(0.6, 0.4), c(600, 400)), both(c(150, 50), c(0.4, 0.6), c(400, 600)),
    both(c(50, 150, 50), c(0.2, 0.4, 0.4), c(300, 400, 300)), both(c(10, 20), c(0.33, 0.67), c(1, 2)))
  for (data in cases) inventory({ session$setInputs(nv_file = upload_file(excel(data)), nv_price = 30); same(nv_weights()$conflict, FALSE); same(inherits(newsvendor(), "error"), FALSE) })
  inventory({ session$setInputs(nv_file = upload_file(excel(cases[[3L]]))); same(newsvendor()$order, 30) })
})
check("B29 the critical ratio decides when rounded shares agree, and a new cost asks again", {
  # 0.33 and 0.67 against 1 and 2: between 0.33 and 0.3333 the targets differ.
  data <- both(c(10, 20), c(0.33, 0.67), c(1, 2))
  inventory({
    session$setInputs(nv_file = upload_file(excel(data)), nv_cost = 10, nv_salvage = 0, nv_price = 14.96)   # cr = 4.96 / 14.96 = 0.33155
    same(nv_weights()$conflict, TRUE); has(conditionMessage(newsvendor()), "Choose the one to use")
    session$setInputs(nv_price = 14.9); same(nv_weights()$conflict, FALSE); same(newsvendor()$target, 10) # cr = 0.3289
    session$setInputs(nv_price = 15.1); same(nv_weights()$conflict, FALSE); same(newsvendor()$target, 20) # cr = 0.3377
  })
})
check("B29 a choice belongs to its file, worksheet and data, and a wrong total is not taken as equal", {
  data <- both(c(50, 150), c(0.601, 0.399), c(596, 404))
  folder <- tempfile(); dir.create(folder); path <- file.path(folder, "two.xlsx"); writexl::write_xlsx(list(First = data, Second = data), path)
  inventory({
    session$setInputs(nv_file = upload_file(path)); choose(session, nv_weights(), "Frequency"); same(newsvendor()$order, 130)
    session$setInputs(nv_worksheet = "Second"); has(conditionMessage(newsvendor()), "Choose the one to use")
    session$setInputs(nv_worksheet = "First")
    session$setInputs(nv_edit_table_cell_edit = list(row = 1L, col = 1L, value = "0.7")); session$setInputs(nv_edit_table_cell_edit = list(row = 2L, col = 1L, value = "0.3"))
    has(conditionMessage(newsvendor()), "Choose the one to use")
    session$setInputs(nv_file = upload_file(excel(both(c(50, 150), c(0.5, 0.4), c(700, 300)))))
    has(conditionMessage(newsvendor()), "Choose the one to use"); choose(session, nv_weights(), "Frequency"); same(newsvendor()$order, 30)
    choose(session, nv_weights(), "Probability"); has(conditionMessage(newsvendor()), "must sum to 1")
  })
})

# ---------------------------------------------------------------- B53
breaks <- function(min, price) data.frame(min_qty = min, unit_price = price)
exact_best <- function(D, S, h, min, price, to) { # every whole quantity, with the price of its own range
  q <- seq_len(to); at <- findInterval(q, pmax(min, 1)); relevant <- D * (price[at] - price[1L]) + D * S / q + h[at] * q / 2
  q[which.min(relevant)]
}
check("B53 a saving of 0.29 on one billion is not a tie", {
  r <- inv_discount(1e6, 100, breaks(c(1, 26180), c(1000, 999.99)), "direct", holding = 2)
  same(r$q, 26180); same(r$price, 999.99); same(r$tie, FALSE); same(r$whole_q, 26180); same(r$total, 1e6 * 999.99 + 1e8 / 26180 + 26180, 1e-12)
  same(r$table$total[1L], 1000020000)
})
check("B53 the course example keeps its answer", {
  # B12 of the earlier list: 6 units a year at 50, S = 1 and I = 20 %. The course rounds up to 2, one unit is cheaper.
  r <- inv_discount(6, 1, breaks(1, 50), "rate", rate_percent = 20)
  same(r$q, 2); same(r$total, 313); same(r$whole_q, 1); same(r$whole_total, 311); same(r$whole_saving, 2); same(r$tie, FALSE)
})
check("B53 one price: 924 is cheaper than 923", {
  one <- inv_discount(6342.20714383, 136.460824389, breaks(1, 117.772160054), "direct", holding = 2.02901400777)
  same(one$q, 924); same(one$whole_q, 924); same(one$tie, FALSE)
})
check("B53 a real tie still takes the smaller quantity, also beside a very expensive price", {
  # TC(10) = 100c + 100 x 10 / 10 + 20 x 10 / 2 = 100c + 200; TC(40) = 100d + 25 + 400, equal when c - d = 2.25.
  for (third in list(NULL, 1e9)) {
    table <- breaks(c(1, 40, if (length(third)) 1000), c(12.25, 10, third))
    r <- inv_discount(100, 10, table, "direct", holding = 20)
    same(r$q, 10); same(r$tie, TRUE); same(r$whole_q, 10)
  }
  r <- inv_discount(100, 10, breaks(c(1, 40), c(12.2501, 10)), "direct", holding = 20); same(r$q, 40); same(r$tie, FALSE)
  r <- inv_discount(100, 10, breaks(c(1, 40), c(12.2499, 10)), "direct", holding = 20); same(r$q, 10); same(r$tie, FALSE)
})
check("B53 300 random cases agree with a search over every whole quantity", {
  set.seed(53)
  for (i in 1:300) {
    D <- round(10^stats::runif(1, 1, 5), 2); S <- round(stats::runif(1, 1, 300), 2); n <- sample(1:4, 1)
    min <- c(1, sort(sample(2:3000, n - 1L))); price <- round(sort(stats::runif(n, 1, 1000), decreasing = TRUE), 2)
    if (stats::runif(1) < 0.5) price <- round(price[1L] - (seq_len(n) - 1L) * stats::runif(1, 0, 0.02), 4)
    percent <- stats::runif(1) < 0.5; h <- if (percent) 0.2 * price else rep(round(stats::runif(1, 0.5, 40), 2), n)
    r <- if (percent) inv_discount(D, S, breaks(min, price), "rate", rate_percent = 20) else inv_discount(D, S, breaks(min, price), "direct", holding = h[1L])
    to <- ceiling(max(sqrt(2 * D * S / min(h)), min)) + 5L
    q <- exact_best(D, S, h, min, price, to)
    cost <- function(q) { at <- findInterval(q, min); D * (price[at] - price[1L]) + D * S / q + h[at] * q / 2 }
    if (abs(cost(r$whole_q) - cost(q)) > 1e-6) stop(sprintf("case %d: %g against %g", i, r$whole_q, q))
    main <- r$table$candidate; relevant <- D * (price - price[1L]) + D * S / main + h * main / 2
    if (abs(relevant[r$best] - min(relevant)) > 1e-7) stop(sprintf("case %d: main candidate", i))
  }
})

# ---------------------------------------------------------------- B55
`$.check_client` <- function(x, name) if (name == "url_search") "?check=1" else NextMethod()
guide <- function(code, check = TRUE) {
  code <- substitute(code); caller <- parent.frame()
  session <- shiny::MockShinySession$new()
  if (check) session$clientData <- structure(list(), class = c("check_client", class(session$clientData)))
  shiny::testServer(inventory_server, session = session, {
    start <- utils::modifyList(defaults, list(holding_mode = "rate", lead_time = 63.2, nv_dist = "normal", nv_table_source = "table", method = "abc"))
    do.call(session$setInputs, start)
    shown <- function() sub("^.*?([0-9] / 9).*$", "\\1", gsub("\\s+", " ", html_of(output$guide)))
    round_of_nine <- function() {
      session$setInputs(method = "abc"); session$setInputs(demand_unit = "year", demand = 1000); session$setInputs(method = "eoq")
      session$setInputs(demand_unit = "day", demand = 4)
      session$setInputs(method = "epq", production = 900); session$setInputs(production = 2000)
      session$setInputs(breaks = "Min_quantity,Unit_price\n1,10\n150,9.9\n100,9.8"); session$setInputs(breaks = "Min_quantity,Unit_price\n1,10\n150,9.9\n500,9.8")
      session$setInputs(nv_dist = "discrete", nv_penalty = 0); session$setInputs(nv_penalty = 6)
      session$setInputs(a_limit = 80, b_limit = 95); session$setInputs(a_limit = 95, b_limit = 99)
    }
    download <- function() { invisible(output$abc_csv); session$flushReact() }
    press <- local({ n <- 0L; function() { n <<- n + 1L; session$setInputs(guide_reset = n); session$flushReact() } })
    run_inside(code, caller, environment())
  })
}
check("B55 two full rounds count 0, 9, 0, 9 and the second one needs a new download", {
  guide({
    same(shown(), "0 / 9")
    round_of_nine(); same(shown(), "8 / 9"); download(); same(shown(), "9 / 9")
    press(); same(shown(), "0 / 9"); session$flushReact(); same(shown(), "0 / 9")
    round_of_nine(); same(shown(), "8 / 9"); download(); same(shown(), "9 / 9")
  })
})
check("B55 starting over half way and twice stays at zero, and a redraw or a tab change alone gives no finished step", {
  guide({
    session$setInputs(method = "eoq"); session$setInputs(demand_unit = "day", demand = 4); same(shown(), "2 / 9")
    press(); same(shown(), "0 / 9"); press(); same(shown(), "0 / 9")
    session$setInputs(display_unit = "week"); session$setInputs(display_unit = "day"); same(shown(), "0 / 9")
    session$setInputs(method = "newsvendor"); same(shown(), "0 / 9")
  })
})
check("B55 a step that is already reached explains how to check it again", {
  guide({
    round_of_nine(); download(); session$setInputs(method = "eoq"); press()
    has(output$guide$html, "already"); session$setInputs(method = "abc"); session$setInputs(method = "eoq"); same(shown(), "1 / 9")
    has(output$guide$html, "already") # the demand is still 4 per working day
  })
})
check("B55 a failed download does not count and the guide stays hidden without ?check=1", {
  guide({
    session$setInputs(a_limit = NA); try(download(), silent = TRUE); same(shown(), "0 / 9")
    session$setInputs(a_limit = 80); download(); same(shown(), "1 / 9")
  })
  guide(same(html_of(output$guide), ""), check = FALSE)
})
findings_finish()
