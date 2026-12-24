# =============================================================================
# Topic: All-units quantity discount
# Nahmias, Chapter 4 - Assignment 5
# Menu: Inventory Planning > Quantity discount
#
# G_j(Q) = lambda c_j + K lambda / Q + I c_j Q / 2,  Q(j) = sqrt(2 K lambda / (I c_j))
# Realizable EOQ, else the break point; choose the lowest annual cost
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

# breaks: minimum quantity of each price range (increasing), prices: unit price of each range
qd_all_units <- function(K, lambda, breaks, prices, I = NA, h_fixed = NA) {
  J <- length(breaks)
  upper <- c(breaks[-1], Inf)
  hj <- if (!is.na(I)) I * prices else rep(h_fixed, J)
  eoq <- sqrt(2 * K * lambda / hj)
  realizable <- eoq >= breaks & eoq < upper
  cand <- ifelse(realizable, eoq, ifelse(eoq < breaks, breaks, NA))
  cand_r <- ifelse(is.na(cand), NA, pmax(ceiling(cand - 1e-9), breaks))
  G <- function(j, q) lambda * prices[j] + K * lambda / q + hj[j] * q / 2
  cost <- sapply(1:J, function(j) if (is.na(cand_r[j])) NA else G(j, cand_r[j]))
  best <- which.min(cost)
  list(table = data.frame(Range = sprintf("%s - %s", breaks, ifelse(is.finite(upper), upper - 1, "and up")),
                          `Unit price` = prices, h = hj, EOQ = eoq,
                          Realizable = ifelse(realizable, "yes", "no"),
                          `Candidate Q` = cand_r, `Annual cost G(Q)` = cost, check.names = FALSE),
       best = best, Q = cand_r[best], cost = cost[best], hj = hj, upper = upper, G = G)
}

inv_qd_cols <- c("Minimum quantity", "Unit price")


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

quantity_discount_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      inv_time_ui(ns, "year", lead = FALSE),
      numericInput(ns("lambda"), "Demand rate lambda", NA, min = 0),
      numericInput(ns("K"), "Order cost K ($)", NA, min = 0),
      inv_holding_ui(ns, mode = "Ic")
    ),
    mainPanel(width = 9,
      page_header("All-units quantity discount", "The price of every unit depends on the order size."),
      h5("Price breaks (any number of ranges)"),
      edit_table_ui(ns("breaks")),
      uiOutput(ns("summary")),
      DT::DTOutput(ns("tab")),
      plotOutput(ns("plot"), height = "360px"),
      formula_box(p("$$G_j(Q) = \\lambda c_j + \\frac{K\\lambda}{Q} + \\frac{I c_j Q}{2}, \\qquad Q^{(j)} = \\sqrt{\\frac{2K\\lambda}{I c_j}}$$"),
                  p("If Q(j) is inside its range it is realizable; if it is below the range use the break point; if it is above, the price is not a candidate. Choose the candidate with the lowest annual cost."))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

quantity_discount_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    br <- edit_table_server("breaks", empty_table(inv_qd_cols, text = integer(0)), text_cols = integer(0))
    calc <- reactive({
      df <- br()
      validate(need(ncol(df) >= 2, "The price table needs the columns Minimum quantity and Unit price."))
      validate_table(df, names(df)[1:2])
      b <- parse_num(df[[1]]); pr <- parse_num(df[[2]])
      validate_inputs(c(list(`Demand rate` = input$lambda, `Order cost K` = input$K),
                        if (input$h_mode == "h") list(h = input$h) else list(`Interest rate I` = input$I),
                        if (input$d_unit == "day") list(`Working days per year` = input$wd)))
      validate(need(input$lambda > 0 && input$K > 0, "Demand and order cost must be positive."),
               need(all(pr > 0) && all(b >= 0), "Every break needs a non-negative quantity and a positive price."),
               need(all(diff(b) > 0), "Price breaks must be in increasing order of quantity."),
               need(all(diff(pr) <= 0), "Unit prices should decrease as the quantity increases."))
      lam <- input$lambda * per_year(input$d_unit, input$wd)
      r <- if (input$h_mode == "h") qd_all_units(input$K, lam, b, pr, h_fixed = input$h)
           else qd_all_units(input$K, lam, b, pr, I = input$I)
      validate(need(all(r$hj > 0), "The holding cost must be positive."))
      c(r, list(lam = lam, b = b, pr = pr))
    })
    output$summary <- renderUI({
      r <- calc()
      summary_box(sprintf("Order %s units at a unit price of %s; annual cost including purchase = %s (about %s orders per year, one every %s).",
                          fmt(r$Q, 0), fmt_money(r$pr[r$best], 3), fmt_money(r$cost),
                          fmt(r$lam / r$Q, 1), period_text(r$Q / r$lam, "week", input$wd)))
    })
    output$tab <- DT::renderDT({
      r <- calc(); tb <- r$table; tb$Best <- ifelse(seq_len(nrow(tb)) == r$best, "<- best", "")
      dt_show(tb, 3)
    })
    output$plot <- renderPlot({
      r <- calc(); qmax <- max(r$b, r$Q, r$table$EOQ) * 1.6
      q <- seq(max(1, min(r$table$EOQ) * 0.2), qmax, length.out = 500)
      cols <- unname(pp_col[c("navy", "orange", "teal", "red", "purple", "gold", "green")])
      allc <- sapply(seq_along(r$b), function(j) r$G(j, q))
      op <- par(mar = c(4, 5.5, 2.5, 1)); on.exit(par(op))
      matplot(q, allc, type = "l", lty = 3, lwd = 1, col = cols[seq_along(r$b)], las = 1,
              xlab = "Order quantity Q", ylab = "", main = "Annual cost curves of all prices")
      mtext("$ per year", 2, line = 4.2)
      for (j in seq_along(r$b)) { s <- q >= r$b[j] & q < r$upper[j]
        lines(q[s], allc[s, j], lwd = 3, col = cols[j]) }
      points(r$Q, r$cost, pch = 19, cex = 1.8, col = pp_col["red"])
      abline(v = r$b[-1], lty = 2, col = "grey70")
      legend("topright", bty = "n", lwd = 3, col = cols[seq_along(r$b)], legend = sprintf("c = %s", r$pr))
    })
  })
}
