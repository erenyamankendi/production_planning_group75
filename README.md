# EMU 341 Production Planning and Control - Group 75

## Group members

| Name | Student ID |
|---|---|
| Elif Yavuz | 2230469052 |
| Eren Yaman Kendi | 2240469025 |
| Metin Bera Süslü | |
| Meltem Demirtaş | |
| Ömer Faruk Fidan | 2210469074 |

An R Shiny course application for forecasting, aggregate planning, learning
curves, facility layout, facility location and inventory planning. The modules
share a common menu.

## Run locally

Clone the repository and open its folder:

```
git clone https://github.com/erenyamankendi/production_planning_group75.git
cd production_planning_group75
```

Install the packages once from the R console:

```r
install.packages(c("shiny", "DT", "readxl", "ggplot2", "forecast", "lpSolve",
                   "writexl", "quadprog"), repos = "https://cloud.r-project.org")
```

Then start the app from the repository folder:

```r
shiny::runApp()
```

In RStudio you can also open `app.R` and click **Run App**.

## Data and calculations

Upload XLSX or CSV data in **Data Management**, select the numeric target and
period column, then choose the calendar interval when using dates. A period
column may hold numbers, Excel dates, ISO dates (2026-01-31), ISO months
(2026-01) or day-first dates (31.01.2026); other text labels are kept as names
and the row order is used. CSV files may be UTF-8 or Windows-1254 (Turkish
Excel); decimal commas in semicolon or tab files are detected unless a decimal
mark is chosen. In Excel sheets the header row is found below title rows, and
note rows below the table are reported instead of imported. Excel sheet
selection and explicit CSV separator/decimal controls are available. Row order
can be used when no period column exists. Edit cells with a double-click; new
target cells are intentionally empty. Sorting and deletion require explicit
user actions. Invalid, duplicate or irregular periods are reported with the
row concerned rather than silently changed.

Within **Forecasting**, choose Stationary Series, Trend Series, Seasonal Series
or Box-Jenkins, select a method, set its parameters, and click **Run Forecast**.
Changing data or settings invalidates old results. **Periods ahead to
forecast** (1 to 60, default 1) adds the forecasts F(t, t+τ) made at the last
observation to the table and plot without refitting: moving averages and
simple exponential smoothing stay flat, Holt adds τ slopes, seasonal methods
use the factor of each later period's season, and Box-Jenkins models give
multi-step forecasts with 95% prediction intervals.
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
checking every set of non-zero weights.

Errors are actual minus forecast. Metrics include only the displayed evaluation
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
Multiplicative seasonal methods require positive observations. Classical
decomposition uses centered moving averages followed by a linear trend on the
seasonally adjusted series; its historical fit uses the fitted sample.

Automatic ARIMA selects by AICc within the displayed bounds. Thorough search
disables stepwise selection; both search modes disable likelihood approximation.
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
| Linear programming | Minimum cost plan with optional overtime, idle time and subcontracting limits. |
| Transportation | Regular time, overtime and subcontracting of each period as sources: north-west corner, cheapest cell first and the verified minimum cost plan. |
| Disaggregation | Square-root rule split among product families, with optional bounds. |

Every plan shows workers, hires, fires, production, inventory, overtime and
subcontracting, the cumulative production and net demand plot, and each cost
item with the total. A fractional workforce is rounded up and the whole-worker
plan is shown next to the original.

## Facility Layout and Facility Location (Assignment 4)

Open either module from the main menu and edit the example cells. Use **Paste
or resize table** to replace a table with a spreadsheet selection (including
column headers) or CSV. The results recalculate as the inputs change. Layout
matrices use department names to match rows and columns across tables.

| Method | Results |
| --- | --- |
| From-to chart | Directed route costs, highlighted maximum cells, incoming and outgoing totals, and total handling cost. |
| Assignment model | Minimum-cost Hungarian assignment. Enter `M` for a forbidden pair. Surplus locations receive zero-cost dummy machines. |
| Pairwise exchange (CRAFT) | Starting and final centroids, cost and savings, and every candidate swap at each iteration through the final local optimum. |
| Factor rating and break-even | Weighted site scores and ranks, total-cost lines, pairwise crossovers, the cheapest sites at a selected volume, the volume range where each site is cheapest and, with a selling price, the profit. |
| Load-distance and centre of gravity | Candidate rankings under rectilinear or Euclidean distance and the load-weighted centre of gravity. |
| Single new facility | Sorted coordinates, cumulative loads and weighted-median solution ranges. The Euclidean solution shows the Weiszfeld iterations starting from the centre of gravity. |

The two distance-based location methods share the same existing points within
a session. The candidate sites are used only for the load-distance comparison.

## Inventory Planning (Assignment 5)

Upload an item list (Excel or CSV) with item code, demand and unit cost; the
ordering/setup cost S, holding cost h, production rate P and lead time can be
added per item. Single-item methods also accept manual input. Choose the time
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
| All-units quantity discount | Editable price breaks (any number of rows, increasing order checked), EOQ per price, realizability, candidate, annual cost including purchases, best order quantity and the cost curves of all prices. |
| Newsvendor (single period) | c_o, c_u (with an optional lost-customer penalty), critical ratio, Q* for normal or discrete demand (entered or uploaded), units to order given the starting inventory, expected mismatch cost. |

Run `Rscript --vanilla tests/run_inventory.R` for the numerical references
(checked against brute-force search, numerical integration and an event
simulation) and `Rscript --vanilla tests/run_inventory_integration.R` for the
Shiny module, uploads and downloads.

Run `Rscript --vanilla tests/run_inventory_course.R` to compare the inventory
calculations with six worked examples from the course slides.

## Verification and structure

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

Run `Rscript --vanilla tests/run_facility_course.R` for six original Assignment 4
examples with hand-calculated expected results.

Run `Rscript --vanilla tests/run_facilities.R` for the Assignment 4 numerical
references and `Rscript --vanilla tests/run_facility_integration.R` for Shiny
input changes and validation.

- `app.R`: common application navigation and module wiring.
- `R/data_management.R`: shared dataset editing and validation.
- `R/forecast_core.R`: calculation functions independent of the interface.
- `R/forecasting.R`: namespaced forecasting interfaces and servers.
- `R/inventory_core.R` and `R/inventory.R`: inventory calculations and their interface.
- `R/ogrenme.R`: learning curve module: first-unit time a, learning rate L and unit u give b, Y(u), cumulative and average time.
- `tests/fixtures/seasonal_demand.csv`: deterministic synthetic example data.

Before publishing, regenerate `manifest.json` with `rsconnect::writeManifest()`
from this application directory and verify the deployed app on Connect Cloud.
Exclude the parent workspace's local package library from version control.
