# =============================================================================
# Topic: EOQ and reorder point
# Nahmias, Chapter 4 - Assignment 5
# Menu: Inventory Planning > EOQ and reorder point
#
# Q* = sqrt(2 K lambda / h),  T = Q / lambda,  G(Q) = K lambda / Q + h Q / 2
# R = lambda tau; if tau > T: R = lambda (tau - n T), n = floor(tau / T) orders on the way
#
# Needs: helpers.R (eoq_policy), abc_analysis.R (item list)
# =============================================================================


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

eoq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      inv_item_picker_ui(ns),
      inv_time_ui(ns, "year", "week"),
      numericInput(ns("lambda"), "Demand rate lambda", NA, min = 0),
      numericInput(ns("K"), "Setup / order cost K ($)", NA, min = 0),
      numericInput(ns("c"), "Unit cost c ($)", NA, min = 0),
      inv_holding_ui(ns),
      numericInput(ns("tau"), "Lead time tau", NA, min = 0),
      numericInput(ns("SS"), "Safety stock (units, optional)", NA, min = 0)
    ),
    mainPanel(width = 9,
      page_header("EOQ and reorder point", "How much to order (Q*) and when to order (R)."),
      uiOutput(ns("warn")), uiOutput(ns("summary")),
      fluidRow(column(5, tableOutput(ns("res"))), column(7, plotOutput(ns("plot"), height = "340px"))),
      plotOutput(ns("cost_plot"), height = "260px"),
      formula_box(p("$$Q^* = \\sqrt{\\frac{2K\\lambda}{h}}, \\quad T = \\frac{Q}{\\lambda}, \\quad G(Q) = \\frac{K\\lambda}{Q} + \\frac{hQ}{2}$$"),
                  p("Reorder point: $$R = \\lambda\\tau$$; if the lead time is longer than a cycle, $$R = \\lambda(\\tau - nT),\\; n = \\lfloor \\tau / T \\rfloor$$ orders are already on the way."))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

eoq_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    inv_item_picker_server(input, output, session)
    calc <- reactive({
      validate_inputs(c(list(`Demand rate` = input$lambda, `Setup cost K` = input$K, `Unit cost c` = input$c,
                             `Lead time` = input$tau, `Working days per year` = input$wd),
                        if (input$h_mode == "h") list(h = input$h) else list(`Interest rate I` = input$I)))
      validate(need(is.na(input$SS) || input$SS >= 0, "The safety stock cannot be negative."),
               need(input$lambda > 0 && input$K > 0, "Demand and setup cost must be positive."))
      h <- inv_h(input, input$c)
      validate(need(isTRUE(h > 0), "The holding cost must be positive."))
      lam <- input$lambda * per_year(input$d_unit, input$wd)
      tau <- input$tau / per_year(input$l_unit, input$wd)
      c(eoq_policy(input$K, lam, h, tau, input$c, if (is.na(input$SS)) 0 else input$SS), list(h = h, K = input$K))
    })
    output$warn <- renderUI({
      p <- calc()
      if (p$n_way > 0) div(class = "alert alert-info", sprintf("The lead time (%s years) is longer than the cycle time (%s years): %d order(s) are already on the way when an order is placed.",
                                                               fmt(p$tau, 4), fmt(p$Tr, 4), p$n_way))
    })
    output$summary <- renderUI({
      p <- calc()
      summary_box(sprintf("Order %s units when the stock falls to %s units; this happens about every %s. Annual cost of this policy: %s (ordering + holding).",
                          fmt(p$Qr, 0), fmt(p$Rr, 0), period_text(p$Tr, input$d_unit, input$wd), fmt_money(sum(p$cost_r[1:2]))))
    })
    output$res <- renderTable({
      p <- calc()
      data.frame(Measure = c("Annual demand lambda", "Holding cost h ($/unit/yr)", "Q* (exact)", "Q (rounded up)",
                             "Orders per year", "Time between orders (years)", "Time between orders (days)",
                             "Annual ordering cost", "Annual holding cost", "Ordering + holding", "Purchase cost",
                             "Lead time (years)", "Orders on the way", "Reorder point R (rounded up)"),
                 Exact = c(fmt(p$lambda), fmt(p$h, 3), fmt(p$Q), "", fmt(p$N, 3), fmt(p$T, 4), fmt(p$T * input$wd, 1),
                           fmt(p$cost[1]), fmt(p$cost[2]), fmt(sum(p$cost[1:2])), fmt(p$cost[3]), fmt(p$tau, 4), "", fmt(p$R, 2)),
                 `Rounded policy` = c("", "", "", fmt(p$Qr, 0), fmt(p$Nr, 3), fmt(p$Tr, 4), fmt(p$Tr * input$wd, 1),
                                      fmt(p$cost_r[1]), fmt(p$cost_r[2]), fmt(sum(p$cost_r[1:2])), fmt(p$cost_r[3]), "",
                                      p$n_way, fmt(p$Rr, 0)), check.names = FALSE)
    })
    output$plot <- renderPlot({
      p <- calc(); u <- if (input$d_unit == "year") "week" else input$d_unit
      f <- per_year(u, input$wd); Tc <- p$Tr * f; tau <- p$tau * f
      t <- seq(0, 3 * Tc, length.out = 600)
      inv <- p$SS + p$Qr - (t %% Tc) / Tc * p$Qr
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      plot(t, inv, type = "l", lwd = 2, col = pp_col["navy"], las = 1, ylim = c(0, p$Qr + p$SS) * 1.1,
           xlab = paste("Time (", u, "s)", sep = ""), ylab = "Inventory level", main = "Inventory level over time")
      abline(h = p$Rr, lty = 2, col = pp_col["red"], lwd = 2)
      if (p$SS > 0) abline(h = p$SS, lty = 3, col = pp_col["grey"])
      arrive <- Tc * 1:3; orders <- arrive - tau
      orders <- orders[orders >= 0]
      points(orders, rep(p$Rr, length(orders)), pch = 25, bg = pp_col["orange"], col = pp_col["orange"], cex = 1.5)
      legend("topright", bty = "n", lwd = c(2, 2, NA), lty = c(1, 2, NA), pch = c(NA, NA, 25),
             pt.bg = pp_col["orange"], col = pp_col[c("navy", "red", "orange")],
             legend = c("Inventory", sprintf("Reorder point R = %s", p$Rr), "Order placed"))
    })
    output$cost_plot <- renderPlot({
      p <- calc(); q <- seq(max(1, p$Q * 0.2), p$Q * 3, length.out = 300)
      oc <- p$K * p$lambda / q; hc <- p$h * q / 2
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      plot(q, oc + hc, type = "l", lwd = 3, col = pp_col["navy"], las = 1, ylim = c(0, max(oc + hc)),
           xlab = "Order quantity Q", ylab = "$ per year", main = "Annual cost curves")
      lines(q, oc, col = pp_col["orange"], lwd = 2, lty = 2); lines(q, hc, col = pp_col["teal"], lwd = 2, lty = 2)
      abline(v = p$Q, lty = 3)
      legend("top", bty = "n", horiz = TRUE, lwd = 2, lty = c(1, 2, 2), col = pp_col[c("navy", "orange", "teal")],
             legend = c("Total G(Q)", "Ordering", "Holding"))
    })
  })
}
