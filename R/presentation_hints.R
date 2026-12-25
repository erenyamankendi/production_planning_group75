pp_presentation_styles <- function() {
  shiny::tags$head(shiny::tags$style(shiny::HTML(
    ".pp-hint { background: #f3f7fa; border-left: 3px solid #46758c;
      color: #24384b; font-size: 16px; line-height: 1.45;
      padding: 9px 12px; margin: 0 0 14px; }
     .pp-hint strong { margin-right: 0.45em; }
     .pp-data-sidebar .pp-side-title { font-size: 15px; font-weight: 600; color: #24384b;
       margin: 18px 0 10px; padding-bottom: 6px; border-bottom: 1px solid #dde3e8; }
     .pp-data-sidebar .pp-side-title:first-child { margin-top: 0; }
     .pp-data-sidebar select.form-control { height: 38px; padding: 6px 10px; font-size: 14px; }
     .pp-data-sidebar .form-group { margin-bottom: 12px; }
     .pp-data-sidebar .shiny-input-container { width: 100%; }
     .pp-details { margin: -4px 0 10px; }
     .pp-details > summary { cursor: pointer; color: #46758c; font-size: 13px; margin-bottom: 8px; }
     .pp-row-actions { display: flex; flex-wrap: wrap; gap: 6px; }
     .pp-row-actions .btn { flex: 1 1 auto; }
     .pp-btn-danger { color: #a94442; border-color: #e3b5b4; }
     .pp-btn-danger:hover, .pp-btn-danger:focus { color: #fff; background: #c9302c; border-color: #ac2925; }
     .pp-help { font-size: 12.5px; margin-top: 10px; }
     .pp-status { display: flex; gap: 10px; align-items: flex-start; padding: 10px 14px; line-height: 1.45; }
     .pp-status > .fa, .pp-status > svg { margin-top: 3px; flex: none; }
     .pp-chips { display: flex; flex-wrap: wrap; gap: 6px; margin: 0 0 12px; }
     .pp-chip { display: inline-flex; align-items: center; gap: 6px; background: #f3f5f7; color: #34495e;
       border: 1px solid #dde3e8; border-radius: 14px; padding: 3px 10px; font-size: 12.5px; }
     .pp-chip-note { background: #fff8e5; border-color: #f0dca6; }
     .pp-data-main table.dataTable td { font-variant-numeric: tabular-nums; }"
  )),
  # Shiny's slider (ion.rangeSlider) simulates a click when its track receives keyboard focus. The click
  # ignores half the handle width, so pressing Tab alone can move the value one step, for example a
  # learning rate from 0.80 to 0.81. Instead, activate the slider at its current value; the arrow keys
  # still move it one step at a time.
  shiny::tags$script(shiny::HTML(
    "document.addEventListener('focus', function (event) {
       var line = event.target;
       if (!line || !line.classList || !line.classList.contains('irs-line') || !window.jQuery) return;
       var slider = jQuery(line).closest('.shiny-input-container').find('.js-range-slider').data('ionRangeSlider');
       if (!slider || slider.options.type !== 'single') return;
       event.stopPropagation();
       slider.current_plugin = slider.plugin_count;
       if (!slider.target) {
         slider.target = 'single';
         slider.coords.p_gap = slider.coords.p_handle / 2;
         slider.coords.p_pointer = slider.coords.p_single_fake + slider.coords.p_handle / 2;
       }
     }, true);"
  )))
}

pp_presentation_hint <- function(label, detail) {
  shiny::tags$p(class = "pp-hint", shiny::tags$strong(label), detail)
}

pp_forecast_hint <- function(method) {
  detail <- switch(method,
    moving_average = "The next forecast is the average of the last N observations. A larger N smooths short-term changes.",
    weighted_average = "Choose how much each recent observation counts. Enter weights from newest to oldest so they sum to 1.",
    ses = "Tracks the series level. Higher alpha gives the most recent observation more influence.",
    holt = "Tracks both level and trend. Alpha updates the level and beta updates the slope.",
    seasonal_factors = "Estimates a repeating seasonal pattern around a stable level. A factor of 1.2 means 20% above the baseline.",
    decomposition = "Centered moving averages help isolate the seasonal pattern. The method forecasts the adjusted trend and restores seasonality.",
    winters = "Updates level, trend and seasonality together. Set the cycle length first. Automatic fitting needs observations after the initial cycles.",
    ar = "Uses past values of the series. The order p gives the number of past values used.",
    ma = "Uses past forecast shocks. The order q gives the number of past shocks used.",
    arma = "Combines past values and past shocks. Use it for a series with a stable level after any needed transformation.",
    arima = "Differencing removes persistent changes in level when appropriate. The orders p, d and q count past values, differences and past shocks.",
    auto_arima = "Searches candidate models using AICc. Open the diagnostics to check whether the residuals still show a pattern.")
  if (!is.null(detail)) pp_presentation_hint("Key idea", detail)
}

pp_plan_hint <- function(method) {
  detail <- switch(method,
    chase = "Adjust the workforce as demand changes. Carry stock when needed to cover closed periods or the ending stock target. Whole workers follow the netting rule W = ceiling((net demand - carried stock) / (K x days)).",
    level = "Keep the same workforce throughout the horizon. Inventory built in quieter periods can cover later demand.",
    mixed = "Choose the periods when the workforce changes. Each level is the smallest constant workforce that covers cumulative net demand until the next change, as in a level plan for each segment.",
    lp = "Minimize total cost while meeting demand and stock requirements. Enable overtime, idle time or subcontracting to test added flexibility.",
    transport_northwest = "Allocate supply in period order, starting at the upper-left eligible cell. This is a starting plan for comparison.",
    transport_least_cost = "Allocate to the cheapest eligible cell first. Compare its cost with the verified Minimum Cost plan.",
    transport_optimal = "Find the least costly feasible allocation across regular production, overtime and subcontracting. Earlier production can be carried forward as stock.",
    disaggregation = "Split in-house production among families. The square-root rule uses each family's setup cost and annual usage and respects entered bounds.")
  if (!is.null(detail)) pp_presentation_hint("Key idea", detail)
}
