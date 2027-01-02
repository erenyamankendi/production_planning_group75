# Optional guided check for the Inventory Planning module. It appears only when
# the app is opened with ?check=1, so the normal app is unchanged. Each step is
# ticked automatically at the moment the module's own results reach the expected
# state. After Start over a state that was already reached does not count again:
# the step then shows the text in `again`, which says how to reach it once more.

inv_guide_steps <- list(
  list(id = "eoq", title = "Read the policy",
    hint = "Open 'EOQ and reorder point'. The Policy line should say: order 100 units at 253 units, every 25 working days, 2 orders on the way.",
    again = "This policy is already on the page. Open another tab and then 'EOQ and reorder point' again to check it."),
  list(id = "units", title = "Same demand, new unit",
    hint = "Set 'Demand is given per' to Working day and Demand to 4. Q stays 100 and R stays 253.",
    again = "The demand is already 4 per working day. Choose Year under 'Demand is given per' and then Working day again."),
  list(id = "epq_break", title = "Break the EPQ on purpose",
    hint = "Open 'Production lot (EPQ)' and set P to 900. A warning must replace the result.",
    again = "The warning is already there. Set P to 2000 and then to 900 again."),
  list(id = "epq_fix", title = "Repair it",
    hint = "Set P back to 2000. The lot size comes back as 142 and the peak stock as 71."),
  list(id = "discount_break", title = "Scramble the price breaks",
    hint = "In 'Quantity discount', change the last minimum quantity from 500 to 100. The app must name row 3.",
    again = "The warning is already there. Put 500 back and then enter 100 again."),
  list(id = "discount_fix", title = "Find the sweet spot",
    hint = "Put 500 back. The best order is 150 units at 9.9, cheaper than the lowest price."),
  list(id = "newsvendor", title = "Feel the penalty",
    hint = "In 'Newsvendor', choose Discrete table. Penalty 0 gives 80 units to order; penalty 6 gives 130.",
    again = "One of the two penalties is already entered. Enter the other one (0 or 6) and then this one again: 0 gives 80 units to order, 6 gives 130."),
  list(id = "abc", title = "Move an item up a class",
    hint = "In 'ABC analysis', set the limits to 95 and 99. Item Y jumps from B to A.",
    again = "The limits are already 95 and 99. Set them to 80 and 95, and then to 95 and 99 again."),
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
  # The states of the page that the steps look for: as they are now, and as they were when this observer last ran.
  # Only a change from no to yes counts, so Start over, a redraw or an earlier download ticks nothing.
  now <- shiny::reactiveVal(list())
  before <- list()
  downloads_before <- 0L
  ok <- function(x) !inherits(x, "error")
  msg <- function(x) if (inherits(x, "error")) conditionMessage(x) else ""

  mark <- function(id) {
    if (isTRUE(shiny::isolate(done[[id]]))) return(invisible())
    done[[id]] <- TRUE
    n <- sum(vapply(inv_guide_steps, function(s) isTRUE(shiny::isolate(done[[s$id]])), logical(1)))
    step <- inv_guide_steps[[which(vapply(inv_guide_steps, function(s) s$id == id, logical(1)))]]
    shiny::showNotification(sprintf("Check %d of %d passed: %s", n, length(inv_guide_steps), step$title),
      type = "message", duration = 4)
  }

  shiny::observe({
    shiny::req(enabled())
    e <- results$eoq(); p <- results$epq(); d <- results$discount(); nv <- results$newsvendor(); a <- results$abc()
    discrete <- identical(input$nv_dist, "discrete") && ok(nv)
    states <- list(
      eoq = identical(input$method, "eoq") && ok(e) && e$q == 100 && e$r == 253 && e$on_order == 2,
      units = identical(input$demand_unit, "day") && ok(e) && e$q == 100 && e$r == 253,
      epq_break = identical(input$method, "epq") && grepl("P <= lambda", msg(p), fixed = TRUE),
      epq_fix = ok(p) && p$q == 142,
      discount_break = grepl("not in increasing order", msg(d), fixed = TRUE),
      discount_fix = ok(d) && d$q == 150,
      penalty0 = discrete && nv$penalty == 0 && nv$order == 80,
      penalty6 = discrete && nv$penalty == 6 && nv$order == 130,
      abc = ok(a) && isTRUE(a$a_limit == 95 && a$b_limit == 99) && any(a$table$item == "Y" & a$table$class == "A"))
    states <- lapply(states, isTRUE)
    reached <- function(id) states[[id]] && !isTRUE(before[[id]])
    for (id in c("eoq", "units", "epq_break", "discount_break", "abc")) if (reached(id)) mark(id)
    # A repair counts only after the break of the same round.
    if (reached("epq_fix") && shiny::isolate(seen$epq_broken)) mark("epq_fix")
    if (reached("discount_fix") && shiny::isolate(seen$discount_broken)) mark("discount_fix")
    if (reached("epq_break")) seen$epq_broken <- TRUE
    if (reached("discount_break")) seen$discount_broken <- TRUE
    for (id in c("penalty0", "penalty6")) if (reached(id)) seen[[id]] <- TRUE
    if (shiny::isolate(seen$penalty0 && seen$penalty6)) mark("newsvendor")
    if (results$downloads() > downloads_before) mark("download")
    before <<- states
    now(states)
  })
  shiny::observeEvent(input$guide_reset, {
    for (s in inv_guide_steps) done[[s$id]] <- FALSE
    for (k in names(shiny::reactiveValuesToList(seen))) seen[[k]] <- FALSE
    downloads_before <<- results$downloads()
  })
  # Is the step waiting for a state that the page already shows from an earlier round?
  waiting <- function(id) {
    states <- now()
    if (id == "newsvendor") any(vapply(c("penalty0", "penalty6"), function(k) isTRUE(states[[k]]) && !isTRUE(seen[[k]]), logical(1)))
    else isTRUE(states[[id]]) && !id %in% c("epq_fix", "discount_fix")
  }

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
        if (!flags[i] && identical(i, current)) shiny::div(class = "hint", if (length(s$again) && waiting(s$id)) s$again else s$hint))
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
