# =============================================================================
# Topic: Forecast monitoring: Trigg's tracking signal - extra module
# Nahmias, Chapter 2 (Sections 2.11, 2.13) - extra module
# Menu: Time Series > Forecast monitoring
#
# E_t = beta e_t + (1 - beta) E_{t-1},  M_t = beta |e_t| + (1 - beta) M_{t-1},  T_t = |E_t / M_t|
# sigma_e = 1.25 MAD
#
# Needs: helpers.R, forecast_data.R, moving_average.R, exponential_smoothing.R, holt.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

trigg_signal <- function(e, beta = 0.1) {
  E <- M <- T <- rep(NA_real_, length(e)); Ep <- 0; Mp <- NA
  for (t in seq_along(e)) {
    if (is.na(e[t])) next
    if (is.na(Mp)) Mp <- abs(e[t])
    E[t] <- beta * e[t] + (1 - beta) * Ep
    M[t] <- beta * abs(e[t]) + (1 - beta) * Mp
    T[t] <- if (M[t] > 0) abs(E[t] / M[t]) else 0
    Ep <- E[t]; Mp <- M[t]
  }
  data.frame(E = E, M = M, T = T)
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

forecast_monitoring_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("series")),
      selectInput(ns("method"), "Forecasting method", c("Exponential smoothing", "Holt", "Moving average")),
      conditionalPanel(sprintf("input['%s'] != 'Moving average'", ns("method")),
        sliderInput(ns("alpha"), "alpha", 0.01, 1, 0.1, 0.01)),
      conditionalPanel(sprintf("input['%s'] == 'Holt'", ns("method")),
        sliderInput(ns("beta_h"), "beta (Holt trend)", 0.01, 1, 0.1, 0.01)),
      conditionalPanel(sprintf("input['%s'] == 'Moving average'", ns("method")),
        numericInput(ns("N"), "N", 3, min = 1)),
      hr(),
      sliderInput(ns("beta"), "Smoothing constant of the tracking signal", 0.05, 0.5, 0.1, 0.05),
      numericInput(ns("limit"), "Signal limit", 0.51, min = 0, step = 0.01),
      helpText("Trigg: for beta = 0.1 a signal above 0.51 indicates non-random (biased) errors.")
    ),
    mainPanel(width = 9,
      page_header("Forecast monitoring", "Trigg's tracking signal and Brown's smoothed MAD."),
      uiOutput(ns("text")),
      plotOutput(ns("plot"), height = "320px"),
      DT::DTOutput(ns("table")),
      formula_box(
        p("$$E_t = \\beta e_t + (1-\\beta)E_{t-1}, \\quad M_t = \\beta |e_t| + (1-\\beta) M_{t-1}, \\quad T_t = \\left|\\frac{E_t}{M_t}\\right|$$"),
        p("Brown: $$MAD_t = \\alpha|F_t - D_t| + (1-\\alpha) MAD_{t-1}, \\qquad \\sigma_e \\approx 1.25\\, MAD$$ Safety stocks should use the forecast error sigma_e."))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

forecast_monitoring_server <- function(id, fc_data) {
  moduleServer(id, function(input, output, session) {
    output$series <- renderUI(helpText(icon("table"), sprintf(" Series: %s (n = %d)",
                                      fc_data()$name, length(fc_data()$D))))
    calc <- reactive({
      D <- fc_data()$D; n <- length(D)
      l <- fc_regression_line(D, min(4, n))
      F <- switch(input$method,
                  "Exponential smoothing" = fc_es(D, input$alpha, l$a + l$b)$fitted,
                  "Holt" = fc_holt(D, input$alpha, input$beta_h, l$a, l$b)$fitted,
                  "Moving average" = fc_ma(D, input$N)$fitted)
      e <- F - D
      tr <- trigg_signal(e, input$beta)
      mad_s <- rep(NA_real_, n); mp <- NA
      for (t in 1:n) if (!is.na(e[t])) { mp <- if (is.na(mp)) abs(e[t]) else input$beta * abs(e[t]) + (1 - input$beta) * mp; mad_s[t] <- mp }
      data.frame(t = 1:n, Demand = D, Forecast = F, Error = e, E_t = tr$E, M_t = tr$M,
                 Signal = tr$T, `Smoothed MAD` = mad_s, `sigma_e = 1.25 MAD` = 1.25 * mad_s,
                 Flag = ifelse(!is.na(tr$T) & tr$T > input$limit, "OUT", ""), check.names = FALSE)
    })
    output$text <- renderUI({
      df <- calc(); k <- sum(df$Flag == "OUT")
      summary_box(sprintf("%d period(s) exceed the limit %s. Cumulative error = %s. Latest sigma_e estimate = %s.",
                          k, fmt(input$limit), fmt(sum(df$Error, na.rm = TRUE)),
                          fmt(tail(na.omit(df$`sigma_e = 1.25 MAD`), 1))))
    })
    output$plot <- renderPlot({
      df <- calc()
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      plot(df$t, df$Signal, type = "b", pch = 19, lwd = 2, col = pp_col["navy"], ylim = c(0, 1),
           las = 1, xlab = "Period", ylab = "T_t", main = "Tracking signal")
      abline(h = input$limit, lty = 2, col = pp_col["red"], lwd = 2)
      out <- df$Flag == "OUT"
      points(df$t[out], df$Signal[out], pch = 19, cex = 1.6, col = pp_col["red"])
    })
    output$table <- DT::renderDT(dt_show(calc(), 3, pageLength = 12))
  })
}
