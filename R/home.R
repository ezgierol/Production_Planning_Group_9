# =============================================================================
# Topic: Home page
# Overview of the application
# Menu: Home
#
# Cards that describe every menu and buttons to download the sample data files.
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

home_card <- function(title, icon_name, items) {
  column(4, div(class = "home-card", h4(icon(icon_name), " ", title),
                tags$ul(lapply(items, tags$li))))
}

home_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    br(),
    h2("Production Planning"),
    p(class = "text-muted",
      "A decision-support tool for the production planner, based on Nahmias, Production and Operations Analysis. ",
      "Choose a topic from the menu at the top; every topic opens a drop-down list of its methods."),
    fluidRow(
      home_card("Strategy", "chess", c("Learning curve", "Capacity planning: make or buy, Manne's model")),
      home_card("Forecasting", "chart-line", c("Data upload (Excel / CSV)", "Moving average, weighted moving average",
                                               "Exponential smoothing, Holt's method", "Compare methods")),
      home_card("Time Series", "wave-square", c("Seasonal factors (simple method)", "Seasonal decomposition",
                                                "Winters' method", "Box-Jenkins: AR, MA, ARMA, ARIMA", "Forecast monitoring"))
    ),
    fluidRow(
      home_card("Aggregate Planning", "industry", c("Data, costs and productivity", "Chase, level and mixed plans",
                                                    "Linear programming", "Transportation method", "Disaggregation")),
      home_card("Facility Layout", "table-cells", c("From-to chart", "Assignment model (Hungarian method)",
                                                    "Pairwise exchange (CRAFT)", "Rank order clustering")),
      home_card("Facility Location", "location-dot", c("Weighted factor rating", "Locational break-even",
                                                       "Load-distance and centre of gravity",
                                                       "Single facility: median rule and Weiszfeld", "Minimax location"))
    ),
    fluidRow(
      home_card("Inventory Planning", "boxes-stacked", c("ABC analysis and policy table", "EOQ and reorder point",
                                                         "Production lot size (EPQ)", "All-units quantity discount",
                                                         "Newsvendor model")),
      column(8, div(class = "home-card",
        h4(icon("download"), " Sample data files"),
        p("Download these files to test the upload buttons. Every module also opens with a textbook example."),
        downloadButton(ns("dl_fc"), "Forecasting data (.xlsx)", class = "btn-sm"), " ",
        downloadButton(ns("dl_fc_csv"), "Forecasting data (.csv)", class = "btn-sm"), " ",
        downloadButton(ns("dl_ap"), "Aggregate planning data (.xlsx)", class = "btn-sm"), " ",
        downloadButton(ns("dl_inv"), "Inventory item list (.xlsx)", class = "btn-sm"),
        br(), br(),
        p(class = "text-muted", "Every input can be changed; the results update automatically.")))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

home_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # sample data files are built here, so the repo needs no data folder
    samples <- list(
      forecast = {
        df <- data.frame(Period = 1:144, `Airline passengers` = as.numeric(datasets::AirPassengers),
                         check.names = FALSE)
        df$`Engine failures` <- c(200, 250, 175, 186, 225, 285, 305, 190, rep(NA, 136))
        df$`Seasonal demand` <- c(10, 20, 26, 17, 12, 23, 30, 22, 16, 33, 34, 26, rep(NA, 132))
        df
      },
      aggregate = data.frame(Period = month.abb,
                             Demand = c(1800, 1500, 1100, 900, 1100, 1600, 2200, 2400, 2600, 2000, 1500, 2000),
                             `Working days` = c(22, 20, 21, 22, 21, 22, 21, 22, 21, 22, 20, 21), check.names = FALSE),
      inventory = data.frame(
        Item = sprintf("I-%03d", 1:12),
        `Annual demand` = c(3200, 1200, 25000, 800, 4500, 150, 9800, 600, 2300, 450, 15000, 700),
        `Unit cost` = c(55, 210, 2.5, 18, 12, 950, 1.2, 35, 7.5, 80, 0.8, 4),
        `Setup cost` = c(40, 60, 25, 30, 35, 120, 20, 30, 25, 50, 15, 20),
        `Holding rate` = c(0.25, 0.25, 0.3, 0.25, 0.25, 0.2, 0.3, 0.25, 0.25, 0.2, 0.3, 0.25),
        `Lead time (days)` = c(10, 21, 5, 7, 14, 30, 4, 12, 8, 15, 3, 6), check.names = FALSE)
    )
    xlsx_dl <- function(key, name) downloadHandler(filename = function() paste0(name, ".xlsx"),
                                                   content = function(file) writexl::write_xlsx(samples[[key]], file))
    output$dl_fc <- xlsx_dl("forecast", "forecast_data")
    output$dl_fc_csv <- downloadHandler(filename = function() "forecast_data.csv",
      content = function(file) utils::write.csv(samples$forecast, file, row.names = FALSE, na = ""))
    output$dl_ap <- xlsx_dl("aggregate", "aggregate_planning_data")
    output$dl_inv <- xlsx_dl("inventory", "inventory_items")
  })
}
