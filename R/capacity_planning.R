# =============================================================================
# Topic: Capacity planning: make or buy
# Nahmias, Chapter 1 (Section 1.11, Example 1.2) - extra module
# Menu: Strategy > Capacity planning
#
# Break-even x = K / (c1 - c2)
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

capacity_planning_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      h5("Make or buy"),
      numericInput(ns("c1"), "Buy price c1 per unit", NA, min = 0),
      numericInput(ns("c2"), "Make cost c2 per unit", NA, min = 0),
      numericInput(ns("Kmb"), "Investment K to make", NA, min = 0)
    ),
    mainPanel(width = 9,
      page_header("Capacity planning", "Break-even of make or buy."),
      uiOutput(ns("mb")), plotOutput(ns("mbplot"), height = "300px"),
      formula_box(p("Break-even: $$x = \\frac{K}{c_1 - c_2}$$"))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

capacity_planning_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    mb <- reactive({
      validate_inputs(list(`Buy price c1` = input$c1, `Make cost c2` = input$c2, `Investment K` = input$Kmb))
      validate(need(input$c1 > input$c2, "The buy price must be larger than the make cost."))
      input$Kmb / (input$c1 - input$c2)
    })
    output$mb <- renderUI({
      x <- mb()
      summary_box(sprintf("Break-even quantity x = %s / (%s - %s) = %s units. Above this volume, making is cheaper.",
                          fmt(input$Kmb, 0), input$c1, input$c2, fmt(x, 0)))
    })
    output$mbplot <- renderPlot({
      x <- mb(); q <- seq(0, max(2 * x, 1), length.out = 100)
      op <- par(mar = c(4, 5.5, 2, 1)); on.exit(par(op))
      plot(q, input$c1 * q, type = "l", lwd = 2, col = pp_col["navy"], las = 1, xlab = "Quantity", ylab = "",
           main = "Cost to buy vs. cost to make")
      lines(q, input$Kmb + input$c2 * q, lwd = 2, col = pp_col["orange"]); abline(v = x, lty = 2)
      legend("topleft", bty = "n", lwd = 2, col = pp_col[c("navy", "orange")], legend = c("Buy: c1 x", "Make: K + c2 x"))
    })
  })
}
