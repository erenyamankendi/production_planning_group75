# Shiny automatically loads the module scripts in R/ before evaluating this file.
local({
  version <- paste(R.version$major, strsplit(R.version$minor, ".", fixed = TRUE)[[1]][1], sep = ".")
  candidates <- c(file.path(getwd(), "..", ".R-library"), file.path(getwd(), ".R-library"),
                  file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", version),
                  file.path(Sys.getenv("USERPROFILE"), "AppData", "Local", "R", "win-library", version))
  .libPaths(c(candidates[dir.exists(candidates)], .libPaths()))
})
required <- c("shiny", "DT", "readxl", "ggplot2", "forecast", "lpSolve")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop(paste("Required R packages are missing:", paste(missing, collapse = ", "),
                                ". Install them with install.packages(), then restart the app."), call. = FALSE)
library(shiny)

ui <- navbarPage("Production Planning & Control", id = "main_tab",
  tabPanel("Data Management", data_management_ui("data")),
  tabPanel("Forecasting", forecasting_ui("forecasting")),
  tabPanel("Aggregate Planning", aggregate_planning_ui("aggregate"), value = "aggregate"),
  tabPanel("Learning Curve", learning_ui("learning")),
  tabPanel("Facility Layout", facility_layout_ui("facility_layout"), value = "facility_layout"),
  tabPanel("Facility Location", facility_location_ui("facility_location"), value = "facility_location"),
  tabPanel("Inventory Planning", inventory_ui("inventory"), value = "inventory"),
  header = tagList(pp_presentation_styles(), tags$head(
    tags$link(rel = "stylesheet", href = "facility-tables.css"),
    tags$script(src = "facility-tables.js", defer = "defer"))),
  footer = tags$div(style = "padding: 12px 16px; color: #555;", "EMU 341 - Group 75 | Production Planning & Control")
)

server <- function(input, output, session) {
  dataset <- data_management_server("data")
  forecast_offer <- reactiveVal(NULL)
  send_forecast <- function(snapshot) {
    previous <- isolate(forecast_offer())
    snapshot$revision <- if (is.null(previous)) 1L else previous$revision + 1L
    forecast_offer(snapshot)
  }
  forecasting_server("forecasting", data_bundle = dataset, send_forecast = send_forecast)
  aggregate_planning_server("aggregate", forecast_offer = forecast_offer,
    show_planning = function() updateNavbarPage(session, "main_tab", selected = "aggregate"))
  learning_server("learning")
  facility_layout_server("facility_layout")
  facility_location_server("facility_location")
  inventory_server("inventory")
}

shinyApp(ui, server)
