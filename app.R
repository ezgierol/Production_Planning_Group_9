library(shiny)

# Every topic is one file in the R/ folder (Shiny loads them automatically).
# A topic file defines <topic>_ui() and <topic>_server(); one line in the
# menu below and one line in the server make it a page of the app.
# The top menu shows only the main titles; their topics open as drop-down lists.

ui <- navbarPage("Production Planning",
                 theme = bslib::bs_theme(version = 5, bootswatch = "flatly", primary = "#1f4e79"),
                 header = tags$head(tags$style(HTML(app_css))),
                 collapsible = TRUE,

                 tabPanel("Home", home_ui("home")),

                 navbarMenu("Strategy",
                   tabPanel("Learning Curve", learning_curve_ui("learning_curve")),
                   tabPanel("Capacity Planning", capacity_planning_ui("capacity_planning"))
                 ),

                 navbarMenu("Forecasting",
                   "Stationary series",
                   tabPanel("Moving Average", moving_average_ui("moving_average")),
                   tabPanel("Weighted Moving Average", weighted_moving_average_ui("weighted_moving_average")),
                   tabPanel("Exponential Smoothing", exponential_smoothing_ui("exponential_smoothing")),
                   tabPanel("Seasonal Factors", seasonal_factors_ui("seasonal_factors")),
                   "----",
                   "Trend series",
                   tabPanel("Holt's Method", holt_ui("holt")),
                   "----",
                   "Seasonal series",
                   tabPanel("Seasonal Decomposition", seasonal_decomposition_ui("seasonal_decomposition")),
                   tabPanel("Winters' Method", winters_ui("winters")),
                   "----",
                   "Box-Jenkins",
                   tabPanel("Box-Jenkins (AR, MA, ARMA, ARIMA)", box_jenkins_ui("box_jenkins")),
                   "----",
                   tabPanel("Compare Methods", compare_methods_ui("compare_methods"))
                 ),

                 navbarMenu("Aggregate Planning",
                   tabPanel("Heuristic Plans", heuristic_plans_ui("heuristic_plans")),
                   tabPanel("Linear Programming", linear_programming_ui("linear_programming")),
                   tabPanel("Transportation Method", transportation_ui("transportation")),
                   tabPanel("Disaggregation", disaggregation_ui("disaggregation"))
                 ),

                 navbarMenu("Facility Layout",
                   tabPanel("From-To Chart", from_to_chart_ui("from_to_chart")),
                   tabPanel("Assignment Model", assignment_model_ui("assignment_model")),
                   tabPanel("Pairwise Exchange (CRAFT)", pairwise_exchange_ui("pairwise_exchange")),
                   tabPanel("Rank Order Clustering", rank_order_clustering_ui("rank_order_clustering"))
                 ),

                 navbarMenu("Facility Location",
                   tabPanel("Weighted Factor Rating", factor_rating_ui("factor_rating")),
                   tabPanel("Break-Even Analysis", break_even_ui("break_even")),
                   tabPanel("Load-Distance & Centre of Gravity", load_distance_ui("load_distance")),
                   tabPanel("Single New Facility", single_facility_ui("single_facility")),
                   tabPanel("Minimax Location", minimax_ui("minimax"))
                 ),

                 navbarMenu("Inventory Planning",
                   tabPanel("ABC Analysis", abc_analysis_ui("abc_analysis")),
                   tabPanel("EOQ and Reorder Point", eoq_ui("eoq")),
                   tabPanel("Production Lot Size (EPQ)", epq_ui("epq")),
                   tabPanel("Quantity Discount", quantity_discount_ui("quantity_discount")),
                   tabPanel("Newsvendor", newsvendor_ui("newsvendor"))
                 )
)

server <- function(input, output, session) {
  home_server("home")

  # Strategy
  learning_curve_server("learning_curve")
  capacity_planning_server("capacity_planning")

  # Forecasting: every page has its own data upload
  moving_average_server("moving_average")
  weighted_moving_average_server("weighted_moving_average")
  exponential_smoothing_server("exponential_smoothing")
  seasonal_factors_server("seasonal_factors")
  holt_server("holt")
  seasonal_decomposition_server("seasonal_decomposition")
  winters_server("winters")
  box_jenkins_server("box_jenkins")
  compare_methods_server("compare_methods")

  # Aggregate Planning: every page has its own data, productivity and costs
  heuristic_plans_server("heuristic_plans")
  linear_programming_server("linear_programming")
  transportation_server("transportation")
  disaggregation_server("disaggregation")

  # Facility Layout
  from_to_chart_server("from_to_chart")
  assignment_model_server("assignment_model")
  pairwise_exchange_server("pairwise_exchange")
  rank_order_clustering_server("rank_order_clustering")

  # Facility Location
  factor_rating_server("factor_rating")
  break_even_server("break_even")
  load_distance_server("load_distance")
  single_facility_server("single_facility")
  minimax_server("minimax")

  # Inventory Planning: every page has its own data (EOQ and EPQ can load their own item list)
  abc_analysis_server("abc_analysis")
  eoq_server("eoq")
  epq_server("epq")
  quantity_discount_server("quantity_discount")
  newsvendor_server("newsvendor")
}

shinyApp(ui, server)
