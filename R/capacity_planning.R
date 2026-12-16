# =============================================================================
# Topic: Capacity planning: make or buy, Manne's model
# Nahmias, Chapter 1 (Section 1.11, Examples 1.2-1.3) - extra module
# Menu: Strategy > Capacity planning
#
# Break-even x = K / (c1 - c2)
# Manne: C(x) = k (xD)^a / (1 - exp(-r x)),  u / (e^u - 1) = a,  x* = u / r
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
      h5("Make or buy (Example 1.2)"),
      numericInput(ns("c1"), "Buy price c1 per unit", 50, min = 0),
      numericInput(ns("c2"), "Make cost c2 per unit", 35, min = 0),
      numericInput(ns("Kmb"), "Investment K to make", 8e6, min = 0),
      hr(),
      h5("Manne's capacity expansion model (Example 1.3)"),
      numericInput(ns("k"), "k in f(y) = k y^a ($ million)", 0.0107, min = 0, step = 0.0001),
      numericInput(ns("aexp"), "a (economies of scale, 0 < a < 1)", 0.62, min = 0.01, max = 0.99, step = 0.01),
      numericInput(ns("D"), "Annual demand growth D", 5000, min = 0),
      numericInput(ns("r"), "Discount rate r", 0.16, min = 0.001, step = 0.01)
    ),
    mainPanel(width = 9,
      page_header("Capacity planning", "Break-even of make or buy and the optimal timing and size of plant additions."),
      uiOutput(ns("mb")), plotOutput(ns("mbplot"), height = "260px"),
      uiOutput(ns("manne")), fluidRow(column(6, tableOutput(ns("mtab"))), column(6, plotOutput(ns("mplot"), height = "260px"))),
      formula_box(p("Break-even: $$x = \\frac{K}{c_1 - c_2}$$"),
                  p("Manne: $$C(x) = \\frac{k(xD)^a}{1 - e^{-rx}}, \\quad \\frac{u}{e^u - 1} = a, \\quad x^* = \\frac{u}{r}, \\quad \\text{plant size} = x^* D$$"))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

capacity_planning_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$mb <- renderUI({
      validate(need(isTRUE(input$c1 > input$c2), "The buy price must be larger than the make cost."))
      x <- input$Kmb / (input$c1 - input$c2)
      summary_box(sprintf("Break-even quantity x = %s / (%s - %s) = %s units. Above this volume, making is cheaper.",
                          fmt(input$Kmb, 0), input$c1, input$c2, fmt(x, 0)))
    })
    output$mbplot <- renderPlot({
      req(input$c1 > input$c2); x <- input$Kmb / (input$c1 - input$c2); q <- seq(0, 2 * x, length.out = 100)
      op <- par(mar = c(4, 5.5, 2, 1)); on.exit(par(op))
      plot(q, input$c1 * q, type = "l", lwd = 2, col = pp_col["navy"], las = 1, xlab = "Quantity", ylab = "",
           main = "Cost to buy vs. cost to make")
      lines(q, input$Kmb + input$c2 * q, lwd = 2, col = pp_col["orange"]); abline(v = x, lty = 2)
      legend("topleft", bty = "n", lwd = 2, col = pp_col[c("navy", "orange")], legend = c("Buy: c1 x", "Make: K + c2 x"))
    })
    manne <- reactive({
      validate(need(isTRUE(input$aexp > 0 && input$aexp < 1), "a must be between 0 and 1."),
               need(isTRUE(input$r > 0 && input$D > 0 && input$k > 0), "k, D and r must be positive."))
      u <- stats::uniroot(function(u) u / (exp(u) - 1) - input$aexp, c(1e-6, 50))$root
      x <- u / input$r; size <- x * input$D; cost <- input$k * size^input$aexp
      C <- function(x) input$k * (x * input$D)^input$aexp / (1 - exp(-input$r * x))
      list(u = u, x = x, size = size, cost = cost, C = C)
    })
    output$manne <- renderUI({
      m <- manne()
      summary_box(sprintf("u = %s, so build a new plant every x* = u/r = %s years with a size of %s units costing %s million each.",
                          fmt(m$u, 4), fmt(m$x, 3), fmt(m$size, 0), fmt(m$cost, 3)))
    })
    output$mtab <- renderTable({
      m <- manne()
      data.frame(Measure = c("u (from u/(e^u - 1) = a)", "x* (years between plants)", "Plant size x* D",
                             "Cost per plant f(x* D)", "Present value of all plants C(x*)"),
                 Value = c(fmt(m$u, 4), fmt(m$x, 3), fmt(m$size, 0), fmt(m$cost, 3), fmt(m$C(m$x), 3)))
    })
    output$mplot <- renderPlot({
      m <- manne(); xs <- seq(m$x * 0.2, m$x * 3, length.out = 200)
      op <- par(mar = c(4, 4.5, 2, 1)); on.exit(par(op))
      plot(xs, m$C(xs), type = "l", lwd = 2, col = pp_col["navy"], las = 1, xlab = "Years between plants x",
           ylab = "PV of all costs C(x)", main = "Manne cost function")
      abline(v = m$x, lty = 2, col = pp_col["red"])
    })
  })
}
