# =============================================================================
# Topic: Home page
# Overview of the application
# Menu: Home
#
# Cards that describe every menu. The app opens empty: every page has its own
# data upload (Excel or CSV) or manual entry.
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
    p(class = "text-muted",
      "The app opens empty. On every page, upload your data as an Excel or CSV file or type it into the tables, ",
      "then enter the costs and parameters. Empty cells are never counted as 0."),
    fluidRow(
      home_card("Strategy", "chess", c("Learning curve", "Capacity planning: make or buy")),
      home_card("Forecasting", "chart-line", c("Moving average, weighted moving average, exponential smoothing",
                                               "Seasonal factors (simple method)", "Holt's method",
                                               "Seasonal decomposition, Winters' method",
                                               "Box-Jenkins: AR, MA, ARMA, ARIMA", "Compare methods")),
      home_card("Aggregate Planning", "industry", c("Chase, level and mixed plans", "Linear programming",
                                                    "Transportation method", "Disaggregation"))
    ),
    fluidRow(
      home_card("Facility Layout", "table-cells", c("From-to chart", "Assignment model (Hungarian method)",
                                                    "Pairwise exchange (CRAFT)", "Rank order clustering")),
      home_card("Facility Location", "location-dot", c("Weighted factor rating", "Locational break-even",
                                                       "Load-distance and centre of gravity",
                                                       "Single facility: median rule and Weiszfeld", "Minimax location")),
      home_card("Inventory Planning", "boxes-stacked", c("ABC analysis and policy table", "EOQ and reorder point",
                                                         "Production lot size (EPQ)", "All-units quantity discount",
                                                         "Newsvendor model"))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

home_server <- function(id) {
  moduleServer(id, function(input, output, session) {
  })
}
