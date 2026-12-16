# =============================================================================
# Topic: Production lot size (EPQ)
# Nahmias, Chapter 4 - Assignment 5
# Menu: Inventory Planning > Production lot size (EPQ)
#
# h' = h (1 - lambda / P),  Q* = sqrt(2 K lambda / h'),  H = Q (1 - lambda / P)
# Uptime T1 = Q / P,  downtime T2 = H / lambda
#
# Needs: helpers.R, abc_analysis.R (item list)
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

epq_policy <- function(K, lambda, P, h, c = 0) {
  hp <- h * (1 - lambda / P)
  Q <- sqrt(2 * K * lambda / hp); Qr <- ceiling(Q - 1e-9)
  f <- function(q) list(T1 = q / P, T2 = q / lambda - q / P, T = q / lambda,
                        H = q * (1 - lambda / P),
                        cost = c(Setup = K * lambda / q, Holding = h * q * (1 - lambda / P) / 2,
                                 Production = c * lambda))
  list(Q = Q, Qr = Qr, h_prime = hp, exact = f(Q), rounded = f(Qr))
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

epq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      inv_item_picker_ui(ns),
      numericInput(ns("lambda"), "Demand rate lambda", 1500, min = 0),
      numericInput(ns("P"), "Production rate P (same time unit as demand)", 4000, min = 0),
      numericInput(ns("K"), "Setup cost K ($)", 200, min = 0),
      numericInput(ns("c"), "Unit cost c ($)", 20, min = 0),
      inv_holding_ui(ns, h = 5),
      inv_time_ui(ns, "year", "week"),
      numericInput(ns("tau"), "Lead time for the setup (optional)", 0, min = 0)
    ),
    mainPanel(width = 9,
      page_header("Production lot size (EPQ)", "Items made in the plant at a finite production rate P."),
      uiOutput(ns("summary")),
      fluidRow(column(5, tableOutput(ns("res"))), column(7, plotOutput(ns("plot"), height = "340px"))),
      formula_box(p("$$h' = h\\left(1 - \\frac{\\lambda}{P}\\right), \\quad Q^* = \\sqrt{\\frac{2K\\lambda}{h'}}, \\quad H = Q\\left(1-\\frac{\\lambda}{P}\\right)$$"),
                  p("$$T_1 = \\frac{Q}{P} \\text{ (uptime)}, \\quad T_2 = \\frac{H}{\\lambda} \\text{ (downtime)}, \\quad G(Q) = \\frac{K\\lambda}{Q} + \\frac{hH}{2}$$"))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

epq_server <- function(id, inv_items) {
  moduleServer(id, function(input, output, session) {
    inv_item_picker_server(input, output, session, inv_items)
    calc <- reactive({
      validate(need(ok_nonneg(input$lambda, input$P, input$K, input$c, input$wd, input$tau),
                    "Missing or negative input: every value must be a non-negative number."),
               need(input$lambda > 0 && input$K > 0, "Demand and setup cost must be positive."),
               need(input$P > input$lambda, "The production rate P must be larger than the demand rate lambda (P <= lambda means demand cannot be met)."))
      h <- inv_h(input, input$c)
      validate(need(isTRUE(h > 0), "The holding cost must be positive."))
      f <- per_year(input$d_unit, input$wd)
      r <- epq_policy(input$K, input$lambda * f, input$P * f, h, input$c)
      tau <- input$tau / per_year(input$l_unit, input$wd)
      r$R <- ceiling(input$lambda * f * (tau - floor(tau / r$rounded$T + 1e-9) * r$rounded$T) - 1e-9)
      c(r, list(h = h, f = f, lam = input$lambda * f, Pa = input$P * f, tau = tau))
    })
    output$summary <- renderUI({
      r <- calc(); rr <- r$rounded
      summary_box(sprintf("Produce lots of %s units; a run lasts %s and the line is idle for %s, so a new run starts about every %s. Maximum inventory %s units; annual cost %s.%s",
                          fmt(r$Qr, 0), period_text(rr$T1, input$d_unit, input$wd), period_text(rr$T2, input$d_unit, input$wd),
                          period_text(rr$T, input$d_unit, input$wd), fmt(rr$H, 0), fmt_money(sum(rr$cost[1:2])),
                          if (r$tau > 0) sprintf(" Start the setup when the stock falls to %s units.", r$R) else ""))
    })
    output$res <- renderTable({
      r <- calc(); e <- r$exact; o <- r$rounded
      data.frame(Measure = c("Annual demand", "Annual production rate", "h' = h(1 - lambda/P)", "Lot size Q",
                             "Uptime T1 (years)", "Downtime T2 (years)", "Cycle T (years)", "Max inventory H",
                             "Annual setup cost", "Annual holding cost", "Setup + holding"),
                 Exact = c(fmt(r$lam), fmt(r$Pa), fmt(r$h_prime, 3), fmt(r$Q), fmt(e$T1, 4), fmt(e$T2, 4), fmt(e$T, 4),
                           fmt(e$H), fmt(e$cost[1]), fmt(e$cost[2]), fmt(sum(e$cost[1:2]))),
                 `Rounded policy` = c("", "", "", fmt(r$Qr, 0), fmt(o$T1, 4), fmt(o$T2, 4), fmt(o$T, 4),
                                      fmt(o$H, 1), fmt(o$cost[1]), fmt(o$cost[2]), fmt(sum(o$cost[1:2]))), check.names = FALSE)
    })
    output$plot <- renderPlot({
      r <- calc(); o <- r$rounded; u <- if (input$d_unit == "year") "week" else input$d_unit
      f <- per_year(u, input$wd); T1 <- o$T1 * f; Tc <- o$T * f
      t <- seq(0, 3 * Tc, length.out = 900); tm <- t %% Tc
      inv <- ifelse(tm <= T1, tm / T1 * o$H, o$H - (tm - T1) / (Tc - T1) * o$H)
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      plot(t, inv, type = "l", lwd = 2, col = pp_col["navy"], las = 1, ylim = c(0, o$H * 1.15),
           xlab = paste0("Time (", u, "s)"), ylab = "Inventory level", main = "Inventory level over time")
      for (k in 0:2) rect(k * Tc, 0, k * Tc + T1, o$H * 1.12, col = adjustcolor(pp_col["orange"], 0.12), border = NA)
      abline(h = o$H, lty = 3, col = pp_col["grey"])
      legend("topright", bty = "n", fill = adjustcolor(pp_col["orange"], 0.3), border = NA, legend = "Production (uptime)")
    })
  })
}
