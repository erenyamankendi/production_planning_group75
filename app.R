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

# The address of a style or script file changes with its content, so a browser never keeps using an old copy.
asset <- function(file) paste0(file, "?v=", substr(unname(tools::md5sum(file.path("www", file))), 1L, 8L))

ui <- fluidPage(title = "Production Planning & Control",
  pp_presentation_styles(), tags$head(
    tags$link(rel = "stylesheet", href = asset("facility-tables.css")),
    tags$link(rel = "stylesheet", href = asset("app-shell.css")),
    tags$script(src = asset("facility-tables.js"), defer = "defer"),
    tags$script(src = asset("app-shell.js"), defer = "defer")),
  div(class = "pp-shell", pp_side_menu(),
    tags$main(class = "pp-content",
      div(class = "pp-top", span(class = "pp-home-brand", "Production Planning & Control"),
        actionButton("reset_section", "Reset", icon = icon("rotate-left"), class = "btn-sm pp-reset"),
        actionButton("show_extras", "\u2726 Added by Group 75", class = "pp-extra-button")),
      tabsetPanel(id = "main_tab", type = "hidden", selected = "home",
        tabPanelBody("home", pp_home_ui()),
        tabPanelBody("data", pp_library_ui("library")),
        tabPanelBody("forecasting", forecasting_ui("forecasting", data_ui = data_management_ui("data", shared = TRUE))),
        tabPanelBody("aggregate", aggregate_planning_ui("aggregate")),
        tabPanelBody("learning", learning_ui("learning")),
        tabPanelBody("facility_layout", facility_layout_ui("facility_layout")),
        tabPanelBody("facility_location", facility_location_ui("facility_location")),
        tabPanelBody("inventory", inventory_ui("inventory"))),
      div(class = "pp-footer", "EMU 341 - Group 75 | Production Planning & Control")))
)

server <- function(input, output, session) {
  library <- pp_library_create()
  session$onSessionEnded(library$close)
  pp_library_server("library", library)
  observeEvent(input$home_files, library$add(input$home_files))
  output$home_file_list <- renderUI(pp_home_files(library))
  observeEvent(input$show_extras, showModal(modalDialog(title = "Added by Group 75", easyClose = TRUE,
    pp_extra_list(input$main_tab), footer = modalButton("Close"))))

  # Reset: the browser restores the first values of the boxes and each module clears its results.
  resets <- reactiveValues()
  reset_of <- function(section) reactive(if (is.null(resets[[section]])) 0L else resets[[section]])
  observeEvent(input$reset_section, showModal(modalDialog(title = "Reset this section?", "Your files will stay.", easyClose = TRUE,
    footer = tagList(modalButton("Cancel"), actionButton("reset_yes", "Reset", class = "btn-primary")))))
  observeEvent(input$reset_yes, {
    removeModal()
    section <- input$main_tab
    if (section %in% c("home", "data")) return()
    session$sendCustomMessage("pp-reset", section)
    resets[[section]] <- reset_of(section)() + 1L
  })

  dataset <- data_management_server("data", library = library, reset = reset_of("forecasting"))
  forecast_offer <- reactiveVal(NULL)
  send_forecast <- function(snapshot) {
    previous <- isolate(forecast_offer())
    snapshot$revision <- if (is.null(previous)) 1L else previous$revision + 1L
    forecast_offer(snapshot)
  }
  inventory_offer <- reactiveVal(NULL)
  sent <- 0L
  send_inventory <- function(snapshot) {
    sent <<- sent + 1L
    inventory_offer(c(snapshot, list(revision = sent)))
    updateTabsetPanel(session, "main_tab", selected = "inventory")
  }
  forecasting_server("forecasting", data_bundle = dataset, send_forecast = send_forecast, library = library,
    reset = reset_of("forecasting"), send_inventory = send_inventory)
  aggregate_planning_server("aggregate", forecast_offer = forecast_offer, library = library, reset = reset_of("aggregate"),
    show_planning = function() updateTabsetPanel(session, "main_tab", selected = "aggregate"))
  learning_server("learning")
  facility_layout_server("facility_layout", library = library, reset = reset_of("facility_layout"))
  facility_location_server("facility_location", library = library, reset = reset_of("facility_location"))
  inventory_server("inventory", library = library, forecast_offer = inventory_offer, reset = reset_of("inventory"))
}

shinyApp(ui, server)
