# EMU 341 Production Planning and Control - Group 75

## Group members

| Name | Student ID |
|---|---|
| Elif Yavuz | 2230469052 |
| Eren Yaman Kendi | 2240469025 |
| Metin Bera Süslü | 2230469112 |
| Meltem Demirtaş | 2240469069 |
| Ömer Faruk Fidan | 2210469074 |

An R Shiny course application for forecasting, aggregate planning, learning
curves, facility layout, facility location and inventory planning. The modules
share a common menu.

Live application: https://connect.posit.cloud/erenyamankendi/content/01a0e78c-afb5-33e0-8d46-d32235ec0c5c

## Shared files and menu

The app opens on a start page and every section has the same side menu. Upload
one or more Excel (.xlsx) or CSV files on the start page or in Data Management.
The app suggests a section for each file from its column names, and the user can
change it. The sections list these files under their data source, and each
section still accepts its own upload. **Reset** at the top right puts a section
back to its first state and keeps the files.
Files stay in the current session only. **Check or edit data** changes the values
on the page, and the uploaded file does not change.

## Added by our group

These features are not asked for in the assignments. They are marked with a
star in the app, and **Added by Group 75** lists them with a way to check each.

- Shared files: several uploads that all sections can use.
- Compare methods: hides the last periods, forecasts them with each method and
  ranks the methods by MAD. At most a third of the observations and never more
  than 60 periods can be hidden. Season and settings come from the visible part.
- 95% prediction interval: forecast +/- 1.96 x 1.25 x MAD, because 1.25 x MAD
  estimates the standard deviation of the errors. Box-Jenkins uses its own model.
- Errors over time for Box-Jenkins models.
- Charts show the values under the pointer and open in a large window.
- Send to Inventory Planning: the average forecast becomes the demand, with a
  warning when the forecasts are not constant.
- Additive seasonality next to the multiplicative form of the course.
- Use this method: opens the best method and finds its settings again from all periods.
- Forecast limit: up to the number of observations, at least 12 and at most 60 periods.
- Compare plans: the cost of every planning method in one table.
- Critical months and best periods for the mixed plan.
- Automatic idle cost (daily wage / K) when the wage is a payroll.
- Send to Aggregate Planning (all periods): a forecast becomes planning demand.
- CORELAP: total closeness rating (A = 6, E = 5, I = 4, O = 3, U = 2, X = 1) and
  placement order, with a drawing and its adjacency score (A = 64, E = 16, I = 4,
  O = 1, U = 0, X = -1024). Blocks follow the areas, or are equal squares without areas.
- Layout drawings before and after CRAFT, and a click on two departments to
  exchange them and see the new cost.
- Distances of the From-to chart from the department centres.
- Map of Facility Location, and the best possible point next to the candidates.
- One Excel file for all tables of Facility Layout or Facility Location, and a
  download of the tables that also serves as a template.
- Reset for each section, and file data that can be edited on the page.
- Editable tables with shared departments, delete buttons, undo and direct
  pasting from Excel.
- Manual planning table: periods, demand and working days without a file.

## Run locally

Clone the repository and open its folder:

```
git clone https://github.com/erenyamankendi/production_planning_group75.git
cd production_planning_group75
```

Install the packages once from the R console:

```r
install.packages(c("shiny", "DT", "readxl", "ggplot2", "forecast", "lpSolve",
                   "writexl"), repos = "https://cloud.r-project.org")
```

The tests also need `quadprog`; the app itself does not.

Then start the app from the repository folder:

```r
shiny::runApp()
```

In RStudio you can also open `app.R` and click **Run App**.

## Data and calculations

Choose a file under **Data source** in Forecasting, select the series and the
period column, then the calendar interval when using dates. **Check or edit
data** shows the rows and opens by itself for manual entry. A period
column may hold numbers, Excel dates, ISO dates (2026-01-31), ISO months
(2026-01) or day-first dates (31.01.2026); other text labels are kept as names
and the row order is used. CSV files may be UTF-8 or Windows-1254 (Turkish
Excel); decimal commas in semicolon or tab files are detected unless a decimal
mark is chosen. In Excel sheets the header row is found below title rows, and
note rows below the table are reported instead of imported. Without a header row
the columns are called Column A, Column B and the user chooses them. When the
first row could be either (Plant | 2000), it is kept as data and one button turns
it into column names and back. Numbers
stored as text (30 or 10,5) are read as numbers when they are clear, also next to
number cells, and the page says so; an unclear one (1.500) is named with its cell.
Codes such as 007 stay text, in CSV files too. Dates with a time keep their hours
when one of them is wrong. A total row at the end is left out and can
be added back with one button. Records with missing values stay in the table.
With several worksheets, each section opens the first one that holds its data.
Excel sheet selection and explicit CSV separator/decimal controls are available. Row order
can be used when no period column exists. Edit cells with a double-click; new
target cells are intentionally empty. Sorting and deletion require explicit
user actions. Invalid, duplicate or irregular periods are reported with the
row concerned rather than silently changed.

A column gets its meaning only from the list of accepted names in
`R/column_names.R`, in English and Turkish, with or without a unit such as
(USD) or ($/unit). Upper and lower case, spaces, `_` and `-` make no difference.
No part of a name is enough: Order cancellation cost is not read as the ordering
cost. When no name or more than one name fits, the app asks for the column. It names
the columns of an item list that it does not use. Newsvendor and Site costs have no
box to choose a column, so they can use a similar name (Demand (copies)) and then
say on the page how the column is read. In Forecasting, the only column next to the
periods needs no name. A name that states
a time unit (Monthly demand) has to agree with the unit chosen on the page. All
money values of a file have to be in one currency.

Within **Forecasting**, open **Forecast**, choose a method (grouped as stationary,
trend, seasonal and Box-Jenkins), set its parameters and click **Run Forecast**.
Changing data or settings invalidates old results. **Periods ahead to
forecast** (default 1) adds the forecasts F(t, t+τ) made at the last
observation to the table and plot without refitting: moving averages and
simple exponential smoothing stay flat, Holt adds τ slopes, seasonal methods
use the factor of each later period's season, and Box-Jenkins models give
multi-step forecasts with 95% prediction intervals.
**Load example data** opens a small series for a first look.
With a date period column, seasonal methods start from the cycle of the
calendar interval (for example 12 for monthly data). Methods for stationary
series add a note when the data have a clear trend.
Each method provides forecasts, a plot, MAD, MSE and MAPE. Box-Jenkins methods
also provide coefficient estimates, the fitted model in course notation
(constant c, a_i and b_j: R's moving-average sign and series mean are
converted, and seasonal factors are multiplied out), ACF/PACF, residual
diagnostics and model-based prediction intervals.
Weighted moving-average weights are entered by hand or found by a minimum-MSE
search: non-negative weights summing to 1 for N up to 10, solved exactly by
checking every set of non-zero weights. The weights on the page have six decimals
and add up to 1, so they can be typed back.

Errors follow the course definition, forecast minus actual (e = F - D).
Box-Jenkins residuals are actual minus fitted, as in the model equations. Metrics include only the displayed evaluation
periods; future periods and unavailable warm-up forecasts are excluded. MAPE is
unavailable when an evaluated actual is zero. Historical fitted errors and
parameter-selection scores are explicitly labelled and are not presented as
independent test accuracy. Automatic moving-average windows share a common
evaluation period; ties select the smaller window.

Smoothing supports manual or regression initialization. The initial state
refers to the end of the selected initialization prefix; regression never uses
later observations to determine that state. Manual initialization of simple
exponential smoothing and Holt's method defaults to a prefix of 0: the entered
level and slope are S0 and G0 before the first observation, as in the course,
and every observation is forecast. Winters estimates seasonal starts
from at least two cycles and supports additive or multiplicative seasonality.
Multiplicative seasonality is the default, as in the course, and requires
positive observations. Decomposition uses centered moving averages followed by a linear trend on the
seasonally adjusted series; its historical fit uses the fitted sample. The
missing averages at both ends take the nearest one (odd season length) or the
mean of the two nearest (even), as in the book and this year's slides.

Box-Jenkins has two modules. **ARIMA** starts with the ACF and PACF of the
series, with limits of +/- 2 / sqrt(n), and the user enters p, d and q. AR, MA
and ARMA are its special cases: AR(p) is ARIMA(p,0,0), MA(q) is ARIMA(0,0,q) and
ARMA(p,q) is ARIMA(p,0,q). The result names the special case. In both modules the
user checks the errors and the residual ACF and PACF.

**Auto ARIMA** selects by AICc within the displayed bounds. Thorough search
disables stepwise selection; both search modes disable likelihood approximation.
At most 5 AR and MA terms are used in total. When the stepwise search chooses more,
the thorough search runs instead and the page says so.
Seasonal ARIMA search requires an explicit season length and its checkbox.
Model assumptions, optimizer failures and remaining residual correlation should
be reviewed; a small historical error alone does not establish forecast quality.

## Aggregate Planning (Assignment 3)

Upload periods, demand forecasts and working days (Excel or CSV) or send a
forecast from Forecasting; period names can be edited in the preview. Enter the
starting workforce, starting and ending inventory, K directly or from past
production, workers and days, and the costs. The regular time cost is entered
per planning unit or as a payroll per worker per day, which is divided by K.
Overtime units cost the regular time cost plus the overtime premium.

| Method | How the plan is built |
| --- | --- |
| Chase | Workforce follows net demand each period. Whole workers use the netting rule W = ceiling((net demand - carried stock) / (K x days)). |
| Level | One workforce: the largest cumulative net demand to cumulative capacity ratio. |
| Mixed | The workforce changes only in the selected periods. Each level is the smallest that covers cumulative net demand until the next change, after the stock carried in. |
| Linear programming | Minimum cost plan with optional overtime, idle time and subcontracting limits. Compare plans shows it exactly as set in step 3. A second row shows the resources that are off in step 3, when that is another plan. |
| Transportation | Regular time, overtime and subcontracting of each period as sources: north-west corner, cheapest cell first and the verified minimum cost plan. |
| Disaggregation | Square-root rule split among product families, with optional bounds. |

Every plan shows workers, hires, fires, production, inventory, overtime and
subcontracting, the cumulative production and net demand plot, and each cost
item with the total. A fractional workforce is rounded up and the whole-worker
plan is shown next to the original.

## Facility Layout and Facility Location (Assignment 4)

Open either module from the main menu and edit the example cells, or choose an
Excel file whose worksheets are named Trips, Distances, Coordinates, Assignment
costs and Relationships, or Factors, Site costs, Points and Candidates. Tables
missing from the file keep the values on the page. A table that the calculation
could not use is refused with the reason. When a file has other departments than
the page, the app first says which values would be deleted; one **Undo** brings all
of them back. Enter moves to the next row.
The From-to chart and CRAFT use the same trips, and an empty trip cell is 0.
The results recalculate as the inputs change. Layout matrices use department
names to match rows and columns across tables.

The input tables here, in Inventory Planning and in the manual planning table
work in the same way:

- **Add department**, **Add machine**, **Add site** and similar buttons add one
  entry. The x beside a row or column deletes it, and **Undo** restores the last
  changes one by one.
- Trips, distances and coordinates share their departments. Adding, renaming or
  deleting a department changes all of them.
- Copy cells in Excel, click a cell and paste, with or without the column
  headers. The table grows to fit.
- Cells that still need a value are highlighted. **Edit as text** shows the
  table as comma-separated values.

| Method | Results |
| --- | --- |
| From-to chart | Directed route costs, the three largest cells shaded (the largest in bold), incoming and outgoing totals, and total handling cost. |
| Assignment model | Minimum-cost Hungarian assignment. Enter `M` for a forbidden pair. Surplus locations receive zero-cost dummy machines. |
| Pairwise exchange (CRAFT) | Starting and final centroids, cost and savings, and every candidate swap at each iteration through the final local optimum. |
| CORELAP (added by Group 75) | Total closeness ratings, placement order with reasons, a drawing of the layout and its adjacency score. |
| Factor rating and break-even | Weight x score of every factor, weighted site scores and ranks, total-cost lines, pairwise crossovers, the cheapest sites at a selected volume, the volume range where each site is cheapest and, with a selling price, the profit. |
| Load-distance and centre of gravity | Candidate rankings under rectilinear or Euclidean distance and the load-weighted centre of gravity. |
| Single new facility | Sorted coordinates, cumulative loads and weighted-median solution ranges. The Euclidean solution shows the Weiszfeld iterations starting from the centre of gravity. |

The two distance-based location methods share the same existing points within
a session. The candidate sites are used only for the load-distance comparison.

## Inventory Planning (Assignment 5)

Upload an item list (Excel or CSV) with item code, demand and unit cost; the
ordering/setup cost S, holding cost h, production rate P and lead time can be
added per item. Single-item methods also accept manual input, or the average of
a forecast sent from Forecasting. EOQ, EPQ and the discount model assume a
constant demand, so the app warns when the sent forecasts are not constant. Choose the time
unit of demand, lead time and production rate (working day, week, month, year)
and the working days per year; all values are converted to years before any
calculation. Holding cost is entered as h or as I x c. Order quantities and
reorder points are rounded up and the costs are recalculated for the rounded
policy. Invalid inputs remove the result and its downloads until corrected.

| Method | Results |
| --- | --- |
| ABC analysis | Annual $ volume, sorted items, cumulative %, classes A/B/C with editable limits (default 80% and 95%), Pareto chart, CSV/Excel download. |
| EOQ and reorder point | Q*, orders per year, time between orders, ordering/holding/total cost, R = lambda x tau on the inventory position, orders already on the way when the lead time exceeds the cycle, inventory plot, policy table for every uploaded item. |
| Production lot size (EPQ) | Lot size, uptime, downtime, maximum inventory, annual cost and inventory plot. P <= lambda is rejected. |
| All-units quantity discount | Editable price breaks (any number of rows, increasing order checked), EOQ per price, realizability, candidate, annual cost including purchases and the cost curves of all prices. The selected quantity is the lowest cost among the rounded-up candidates (course rule); the cheapest whole quantity is shown beside it when it costs less. |
| Newsvendor (single period) | c_o, c_u (with an optional lost-customer penalty), critical ratio, Q* for normal or discrete demand (entered or uploaded with a Demand column and a Probability, Frequency or Count column; when two of them disagree the user picks one), units to order given the starting inventory, expected mismatch cost. |

Run `Rscript --vanilla tests/run_inventory.R` for the numerical references
(checked against brute-force search, numerical integration and an event
simulation) and `Rscript --vanilla tests/run_inventory_integration.R` for the
Shiny module, uploads and downloads.

Run `Rscript --vanilla tests/run_inventory_course.R` to compare the inventory
calculations with six worked examples from the course slides.

`Rscript --vanilla tests/run_shared_files.R` checks the shared files, the manual
planning table and the sign of the errors.

## Verification and structure

One command runs every test, from a Bash shell:

```bash
bash tests/run_all.sh
```

It needs the R packages above with `quadprog`, Node.js and Playwright for the
checks in a real browser. Install Playwright once:

```bash
cd tests/browser && npm install && npx playwright install chromium
```

The script reports versions, counts and failures, stops the local server and ends
with an error when a test fails or something is missing. `--r-only` leaves the
browser out. `RSCRIPT` names R when `Rscript` is not on the PATH. The tests run on a
copy and do not change the project. `tests/run_findings_*.R` and
`tests/browser/findings.test.js` hold the checks for findings B26 to B55.
`tests/run_column_names.R` builds more than 60,000 column names from words,
separators, letter case, units and misleading words, and checks that each is read
as the right quantity, or that the app asks or says how it is read.

Run `Rscript --vanilla tests/run_tests.R` from the repository folder.
The suite checks numerical reference cases, initialization, period validation,
CSV/XLSX input and module result invalidation.

Run `Rscript --vanilla tests/run_holt_winters.R` to compare Holt's and Winters'
methods with worked course problems, hand calculations, R's `stats::HoltWinters`
on eight built-in datasets (76 settings) and a grid search of the parameters,
and forecasts several periods ahead with R's `predict()`.

Run `Rscript --vanilla tests/run_aggregate_methods.R` for the Assignment 3
references, including the course's chase, level and mixed plans with whole
workers.

Run `Rscript --vanilla tests/run_facilities.R` for the Assignment 4 numerical
references and `Rscript --vanilla tests/run_facility_integration.R` for Shiny
input changes and validation. `Rscript --vanilla tests/run_facility_files.R`
checks the Excel files of both facility sections, CORELAP and the drawing scores
against worked examples of the course, as does
`tests/run_facility_course.R`. `tests/run_integration.R` runs all nine
forecasting methods on the example series.

- `app.R`: common application navigation and module wiring.
- `R/app_shell.R`: start page, side menu, Reset and the list of features added by the group.
- `R/data_library.R` and `R/data_editor.R`: shared files and the editing of file data in a section.
- `R/data_management.R`: file reading, the data box of Forecasting and period validation.
- `R/column_names.R`: the accepted column names of every section.
- `R/chart_tools.R`: charts with values under the pointer and a large window.
- `R/forecast_core.R`: calculation functions independent of the interface.
- `R/forecasting.R` and `R/forecast_compare.R`: forecasting screens and the comparison of methods.
- `R/aggregate_*.R`: aggregate planning inputs, methods, results and the comparison of plans.
- `R/facility_layout*.R`, `R/facility_corelap.R` and `R/facility_location*.R`: facility models and screens.
- `R/moving_average.R`, `R/weighted_moving_average.R`, `R/exponential_smoothing.R`, `R/holt.R`, `R/winters.R`,
  `R/seasonal_factors.R`, `R/seasonal_decomposition.R`, `R/box_jenkins.R` and `R/forecast_helpers.R`: the first
  version of the forecasting screens. They are kept as a record; the app now uses `R/forecasting.R`.
- `R/facility_inputs.R` and `R/facility_files.R`: editable tables and their Excel files.
- `R/inventory_core.R` and `R/inventory.R`: inventory calculations and their interface.
- `R/ogrenme.R`: learning curve module: first-unit time a, learning rate L and unit u give b, Y(u), cumulative and average time.
- `tests/fixtures/seasonal_demand.csv`: deterministic synthetic example data.

Before publishing, regenerate `manifest.json` with `rsconnect::writeManifest()`
from this application directory and verify the deployed app on Connect Cloud.
