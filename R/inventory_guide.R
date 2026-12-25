# Optional guided check for the Inventory Planning module. It appears only when
# the app is opened with ?check=1, so the normal app is unchanged. Each step is
# ticked automatically when the module's own results reach the expected state.

inv_guide_steps <- list(
  list(id = "eoq", title = "Read the policy",
    hint = "Open 'EOQ and reorder point'. The Policy line should say: order 100 units at 253 units, every 25 working days, 2 orders on the way."),
  list(id = "units", title = "Same demand, new unit",
    hint = "Set 'Demand is given per' to Working day and Demand to 4. Q stays 100 and R stays 253."),
  list(id = "epq_break", title = "Break the EPQ on purpose",
    hint = "Open 'Production lot size (EPQ)' and set P to 900. A warning must replace the result."),
  list(id = "epq_fix", title = "Repair it",
    hint = "Set P back to 2000. The lot size comes back as 142 and the peak stock as 71."),
  list(id = "discount_break", title = "Scramble the price breaks",
    hint = "In 'Quantity discount', change the last minimum quantity from 500 to 100. The app must name row 3."),
  list(id = "discount_fix", title = "Find the sweet spot",
    hint = "Put 500 back. The best order is 150 units at 9.9, cheaper than the lowest price."),
  list(id = "newsvendor", title = "Feel the penalty",
    hint = "In 'Newsvendor', choose Discrete table. Penalty 0 gives 80 units to order; penalty 6 gives 130."),
  list(id = "abc", title = "Move an item up a class",
    hint = "In 'ABC analysis', set the limits to 95 and 99. Item Y jumps from B to A."),
  list(id = "download", title = "Take the result with you",
    hint = "Download any ABC or policy table and open it. The numbers match the screen."))

inv_guide_styles <- function() shiny::tags$style(shiny::HTML("
  .inv-guide { position: fixed; right: 18px; top: 64px; width: 350px; z-index: 1050; background: #fff;
    border-radius: 12px; box-shadow: 0 10px 30px rgba(20, 40, 60, .25); font-size: 13.5px; overflow: hidden; }
  .inv-guide-head { background: linear-gradient(120deg, #24384b, #2f6690); color: #fff; padding: 12px 14px; cursor: pointer; }
  .inv-guide-head b { font-size: 15px; } .inv-guide-head span { float: right; font-weight: 600; }
  .inv-guide-bar { height: 7px; background: rgba(255,255,255,.25); border-radius: 4px; margin-top: 8px; }
  .inv-guide-bar div { height: 100%; border-radius: 4px; background: #7ee0a1; transition: width .6s ease; }
  .inv-guide-body { max-height: 52vh; overflow-y: auto; padding: 6px 10px 10px; }
  .inv-guide.collapsed .inv-guide-body { display: none; }
  .inv-step { padding: 7px 8px; border-radius: 8px; margin: 4px 0; color: #9aa5b1; }
  .inv-step .num { display: inline-block; width: 22px; height: 22px; line-height: 22px; text-align: center;
    border-radius: 50%; background: #e7ecf1; color: #6b7886; font-weight: 700; margin-right: 8px; }
  .inv-step.done { color: #2b7a4b; } .inv-step.done .num { background: #2b9a5b; color: #fff; }
  .inv-step.current { color: #24384b; background: #fff8e5; border: 1px solid #f0dca6; animation: inv-pulse 1.8s ease-in-out infinite; }
  .inv-step.current .num { background: #f0a500; color: #fff; }
  .inv-step .hint { margin: 5px 0 0 30px; color: #4b5b6b; }
  @keyframes inv-pulse { 0%,100% { box-shadow: 0 0 0 0 rgba(240,165,0,.0); } 50% { box-shadow: 0 0 0 4px rgba(240,165,0,.25); } }
  .inv-guide-win { margin: 8px 0 2px; padding: 12px; border-radius: 10px; text-align: center; color: #fff;
    background: linear-gradient(120deg, #2b9a5b, #2f6690); animation: inv-pop .5s ease-out; }
  .inv-guide-win b { font-size: 17px; display: block; }
  @keyframes inv-pop { from { transform: scale(.85); opacity: 0; } to { transform: scale(1); opacity: 1; } }
"))

inv_guide_server <- function(input, output, session, results) {
  enabled <- shiny::reactive(grepl("(^|[?&])check=1", session$clientData$url_search %||% ""))
  done <- shiny::reactiveValues()
  seen <- shiny::reactiveValues(penalty0 = FALSE, penalty6 = FALSE, epq_broken = FALSE, discount_broken = FALSE)
  ok <- function(x) !inherits(x, "error")
  msg <- function(x) if (inherits(x, "error")) conditionMessage(x) else ""

  mark <- function(id) {
    if (isTRUE(done[[id]])) return(invisible())
    done[[id]] <- TRUE
    n <- sum(vapply(inv_guide_steps, function(s) isTRUE(done[[s$id]]), logical(1)))
    step <- inv_guide_steps[[which(vapply(inv_guide_steps, function(s) s$id == id, logical(1)))]]
    shiny::showNotification(sprintf("Check %d of %d passed: %s", n, length(inv_guide_steps), step$title),
      type = "message", duration = 4)
  }

  shiny::observe({
    shiny::req(enabled())
    e <- results$eoq(); p <- results$epq(); d <- results$discount(); nv <- results$newsvendor(); a <- results$abc()
    if (identical(input$method, "eoq") && ok(e) && e$q == 100 && e$r == 253 && e$on_order == 2) mark("eoq")
    if (identical(input$demand_unit, "day") && ok(e) && e$q == 100 && e$r == 253) mark("units")
    if (identical(input$method, "epq") && grepl("P <= lambda", msg(p), fixed = TRUE)) { seen$epq_broken <- TRUE; mark("epq_break") }
    if (shiny::isolate(seen$epq_broken) && ok(p) && p$q == 142) mark("epq_fix")
    if (grepl("not in increasing order", msg(d), fixed = TRUE)) { seen$discount_broken <- TRUE; mark("discount_break") }
    if (shiny::isolate(seen$discount_broken) && ok(d) && d$q == 150) mark("discount_fix")
    if (identical(input$nv_dist, "discrete") && ok(nv)) {
      if (nv$penalty == 0 && nv$order == 80) seen$penalty0 <- TRUE
      if (nv$penalty == 6 && nv$order == 130) seen$penalty6 <- TRUE
      if (shiny::isolate(seen$penalty0 && seen$penalty6)) mark("newsvendor")
    }
    if (ok(a) && isTRUE(a$a_limit == 95 && a$b_limit == 99) && any(a$table$item == "Y" & a$table$class == "A")) mark("abc")
    if (results$downloads() > 0) mark("download")
  })
  shiny::observeEvent(input$guide_reset, {
    for (s in inv_guide_steps) done[[s$id]] <- FALSE
    for (k in names(shiny::reactiveValuesToList(seen))) seen[[k]] <- FALSE
  })

  output$guide <- shiny::renderUI({
    shiny::req(enabled())
    ns <- session$ns
    flags <- vapply(inv_guide_steps, function(s) isTRUE(done[[s$id]]), logical(1))
    n <- sum(flags); total <- length(flags)
    current <- which(!flags)[1]
    steps <- lapply(seq_along(inv_guide_steps), function(i) {
      s <- inv_guide_steps[[i]]
      state <- if (flags[i]) "done" else if (identical(i, current)) "current" else ""
      shiny::div(class = paste("inv-step", state),
        shiny::span(class = "num", if (flags[i]) "\u2713" else i), shiny::tags$b(s$title),
        if (!flags[i] && identical(i, current)) shiny::div(class = "hint", s$hint))
    })
    shiny::div(class = "inv-guide", id = ns("guide_panel"),
      inv_guide_styles(),
      shiny::div(class = "inv-guide-head", onclick = "this.parentNode.classList.toggle('collapsed')",
        shiny::tags$b("Guided check"), shiny::span(sprintf("%d / %d", n, total)),
        shiny::div(style = "opacity:.85; font-size:12px; margin-top:2px;",
          if (n == total) "Every check passed." else "Every step ticks itself when the app shows the right result."),
        shiny::div(class = "inv-guide-bar", shiny::div(style = sprintf("width:%d%%;", round(100 * n / total))))),
      shiny::div(class = "inv-guide-body",
        if (n == total) shiny::div(class = "inv-guide-win", shiny::tags$b("All 9 checks passed"),
          "The inventory module behaves as specified. Ready to publish."),
        steps,
        shiny::actionLink(ns("guide_reset"), "Start over", style = "font-size:12px;")))
  })
}
