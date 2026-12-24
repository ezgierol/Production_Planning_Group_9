# =============================================================================
# Topic: Single period model (newsvendor)
# Nahmias, Chapter 5 - Assignment 5
# Menu: Inventory Planning > Newsvendor
#
# c_o = c - v,  c_u = p - c + penalty,  F(Q*) = c_u / (c_u + c_o)
# Normal: Q* = mu + z sigma; discrete: smallest Q with F(Q) >= critical ratio
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

nv_normal <- function(mu, sigma, cu, co) {
  cr <- cu / (cu + co); z <- stats::qnorm(cr); Q <- mu + z * sigma
  L <- function(q) { zz <- (q - mu) / sigma; sigma * (stats::dnorm(zz) - zz * (1 - stats::pnorm(zz))) }
  G <- function(q) co * (q - mu + L(q)) + cu * L(q)
  list(cr = cr, z = z, Q = Q, Qr = ceiling(Q - 1e-9), G = G, L = L)
}

nv_discrete <- function(d, p, cu, co) {
  o <- order(d); d <- d[o]; p <- p[o] / sum(p)
  cr <- cu / (cu + co); Fc <- cumsum(p)
  k <- which(Fc >= cr - 1e-12)[1]
  G <- sapply(d, function(q) sum(p * (co * pmax(q - d, 0) + cu * pmax(d - q, 0))))
  list(cr = cr, Q = d[k], table = data.frame(Demand = d, Probability = p, `F(Q)` = Fc,
                                             `Expected cost G(Q)` = G, check.names = FALSE))
}

inv_nv_cols <- c("Demand", "Probability")


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

newsvendor_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      numericInput(ns("c"), "Unit cost c", NA, min = 0),
      numericInput(ns("p"), "Selling price p", NA, min = 0),
      numericInput(ns("v"), "Salvage value v", NA, min = 0),
      numericInput(ns("b"), "Penalty for a lost customer (optional)", NA, min = 0),
      numericInput(ns("u"), "Starting inventory u (optional)", NA, min = 0),
      radioButtons(ns("dist"), "Demand", c("Normal" = "normal", "Discrete table" = "discrete"), inline = TRUE),
      conditionalPanel(sprintf("input['%s'] == 'normal'", ns("dist")),
        numericInput(ns("mu"), "Mean", NA, min = 0), numericInput(ns("sigma"), "Standard deviation", NA, min = 0))
    ),
    mainPanel(width = 9,
      page_header("Single period model (newsvendor)", "Order once for one selling season."),
      conditionalPanel(sprintf("input['%s'] == 'discrete'", ns("dist")),
        h5("Discrete demand distribution (probabilities or frequencies)"), edit_table_ui(ns("dtab"))),
      uiOutput(ns("summary")),
      fluidRow(column(5, tableOutput(ns("res"))), column(7, plotOutput(ns("plot"), height = "320px"))),
      conditionalPanel(sprintf("input['%s'] == 'discrete'", ns("dist")), DT::DTOutput(ns("dres"))),
      formula_box(p("$$c_o = c - v, \\qquad c_u = p - c + \\text{penalty}, \\qquad F(Q^*) = \\frac{c_u}{c_u + c_o}$$"),
                  p("Normal demand: $$Q^* = \\mu + z\\sigma$$ Discrete demand: the smallest Q with F(Q) >= critical ratio. With starting stock u, order Q* - u if u < Q*, otherwise nothing."))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

newsvendor_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    dtab <- edit_table_server("dtab", empty_table(inv_nv_cols, text = integer(0)), text_cols = integer(0))
    calc <- reactive({
      validate_inputs(list(`Unit cost c` = input$c, `Selling price p` = input$p, `Salvage value v` = input$v))
      b0 <- if (is.na(input$b)) 0 else input$b       # optional values: empty means none
      u0 <- if (is.na(input$u)) 0 else input$u
      validate(need(b0 >= 0 && u0 >= 0, "The penalty and the starting inventory cannot be negative."),
               need(input$p > input$c, "The selling price must be larger than the unit cost."),
               need(input$v < input$c, "The salvage value must be smaller than the unit cost."))
      co <- input$c - input$v; cu <- input$p - input$c + b0
      if (input$dist == "normal") {
        validate_inputs(list(Mean = input$mu, `Standard deviation` = input$sigma))
        validate(need(isTRUE(input$sigma > 0), "The standard deviation must be positive."))
        r <- nv_normal(input$mu, input$sigma, cu, co); Q <- r$Qr
      } else {
        df <- dtab()
        validate(need(ncol(df) >= 2, "The table needs the columns Demand and Probability."))
        validate_table(df, names(df)[1:2])
        d <- parse_num(df[[1]]); p <- parse_num(df[[2]])
        validate(need(all(p >= 0) && sum(p) > 0, "Enter demand values with non-negative probabilities."))
        r <- nv_discrete(d, p, cu, co); Q <- r$Q
      }
      c(r, list(co = co, cu = cu, Qfinal = Q, u0 = u0, order = max(0, Q - u0)))
    })
    output$summary <- renderUI({
      r <- calc()
      summary_box(sprintf("Stock up to %s units (critical ratio %s). %s",
                          fmt(r$Qfinal, 0), fmt(r$cr, 3),
                          if (r$u0 > 0) sprintf("You already have %s units, so order %s units.", fmt(r$u0, 0), fmt(r$order, 0))
                          else sprintf("Order %s units.", fmt(r$order, 0))))
    })
    output$res <- renderTable({
      r <- calc()
      m <- c("Overage cost c_o = c - v", "Underage cost c_u = p - c + penalty", "Critical ratio c_u/(c_u + c_o)")
      v <- c(fmt(r$co, 3), fmt(r$cu, 3), fmt(r$cr, 4))
      if (input$dist == "normal") {
        m <- c(m, "z", "Q* = mu + z sigma (exact)", "Q* rounded up", "Expected cost G(Q*)")
        v <- c(v, fmt(r$z, 4), fmt(r$Q, 2), fmt(r$Qr, 0), fmt(r$G(r$Qr), 3))
      } else { m <- c(m, "Q*"); v <- c(v, fmt(r$Q, 0)) }
      data.frame(Measure = c(m, "Starting inventory u", "Order quantity"), Value = c(v, fmt(r$u0, 0), fmt(r$order, 0)))
    })
    output$plot <- renderPlot({
      r <- calc()
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      if (input$dist == "normal") {
        x <- seq(input$mu - 3.5 * input$sigma, input$mu + 3.5 * input$sigma, length.out = 300)
        plot(x, stats::pnorm(x, input$mu, input$sigma), type = "l", lwd = 2, col = pp_col["navy"], las = 1,
             xlab = "Q", ylab = "F(Q)", main = "Demand distribution and the critical ratio")
      } else {
        tb <- r$table
        plot(tb$Demand, tb$`F(Q)`, type = "s", lwd = 2, col = pp_col["navy"], las = 1, ylim = c(0, 1),
             xlab = "Q", ylab = "F(Q)", main = "Demand distribution and the critical ratio")
        points(tb$Demand, tb$`F(Q)`, pch = 19, col = pp_col["navy"])
      }
      abline(h = r$cr, lty = 2, col = pp_col["red"], lwd = 2)
      abline(v = r$Qfinal, lty = 2, col = pp_col["orange"], lwd = 2)
      legend("bottomright", bty = "n", lwd = 2, lty = c(1, 2, 2), col = pp_col[c("navy", "red", "orange")],
             legend = c("F(Q)", "Critical ratio", "Q*"))
    })
    output$dres <- DT::renderDT({ r <- calc(); req(input$dist == "discrete"); dt_show(r$table, 3) })
  })
}
