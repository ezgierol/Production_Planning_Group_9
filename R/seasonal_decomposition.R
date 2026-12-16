# =============================================================================
# Topic: Seasonal decomposition using moving averages
# Nahmias, Chapter 2 (Section 2.9, Example 2.7) - Assignment 2
# Menu: Time Series > Seasonal decomposition
#
# Centered MA(N) -> ratio D_t / CMA_t -> average like periods -> norm to N
# Deseasonalize, forecast (trend line, Holt or MA), reseasonalize
#
# Needs: helpers.R, forecast_data.R, moving_average.R, holt.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

fc_centered_ma <- function(D, N, fill_ends = TRUE) {
  n <- length(D); cma <- rep(NA_real_, n)
  if (N %% 2 == 1) {
    k <- (N - 1) / 2
    for (t in (k + 1):(n - k)) cma[t] <- mean(D[(t - k):(t + k)])
  } else {
    k <- N / 2
    ma <- rep(NA_real_, n)                     # ma[t] = MA centred at t + 0.5
    for (t in k:(n - k)) ma[t] <- mean(D[(t - k + 1):(t + k)])
    for (t in (k + 1):(n - k)) cma[t] <- (ma[t - 1] + ma[t]) / 2
  }
  filled <- rep(FALSE, n)
  if (fill_ends) {
    ok <- which(!is.na(cma))
    if (length(ok) >= 2) {
      first2 <- mean(cma[ok[1:2]]); last2 <- mean(cma[ok[(length(ok) - 1):length(ok)]])
      if (ok[1] > 1) { cma[1:(ok[1] - 1)] <- first2; filled[1:(ok[1] - 1)] <- TRUE }
      if (max(ok) < n) { cma[(max(ok) + 1):n] <- last2; filled[(max(ok) + 1):n] <- TRUE }
    }
  }
  list(cma = cma, filled = filled)
}

# trend_method: "line" (least squares on deseasonalized data), "holt", "ma"
fc_decomposition <- function(D, N, h = N, fill_ends = TRUE, trend_method = "line",
                             alpha = 0.2, beta = 0.1, ma_N = N) {
  n <- length(D); pos <- ((1:n) - 1) %% N + 1
  cm <- fc_centered_ma(D, N, fill_ends)
  ratio <- D / cm$cma
  c_raw <- tapply(ratio, pos, function(x) mean(x, na.rm = TRUE))
  cfac <- as.numeric(c_raw) * N / sum(c_raw)
  deseas <- D / cfac[pos]
  fpos <- ((n + 1:h) - 1) %% N + 1
  if (trend_method == "line") {
    ln <- fc_regression_line(deseas, n)
    base_fit <- ln$a + ln$b * (1:n)          # fitted trend (not one-step)
    base_fut <- ln$a + ln$b * (n + 1:h)
    info <- sprintf("Deseasonalized trend line: D = %.3f + %.4f t", ln$a, ln$b)
  } else if (trend_method == "holt") {
    ln <- fc_regression_line(deseas, min(n, 2 * N))
    hr <- fc_holt(deseas, alpha, beta, ln$a, ln$b, h)
    base_fit <- hr$fitted; base_fut <- hr$future
    info <- sprintf("Holt on deseasonalized data (alpha = %.2f, beta = %.2f, S0 = %.3f, G0 = %.4f)",
                    alpha, beta, ln$a, ln$b)
  } else {
    mr <- fc_ma(deseas, ma_N, h)
    base_fit <- mr$fitted; base_fut <- mr$future
    info <- sprintf("MA(%d) of the deseasonalized data", ma_N)
  }
  list(cma = cm$cma, filled = cm$filled, ratio = ratio, factors = cfac,
       factors_raw = as.numeric(c_raw), deseas = deseas, pos = pos,
       fitted = base_fit * cfac[pos], future = base_fut * cfac[fpos],
       base_fit = base_fit, base_fut = base_fut, info = info)
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

seasonal_decomposition_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("series")),
      numericInput(ns("N"), "Season length N", 4, min = 2, step = 1),
      checkboxInput(ns("fill"), "Fill the ends with the average of the nearest two centered MAs (as in Example 2.7)", TRUE),
      radioButtons(ns("trend"), "Forecast the deseasonalized series with",
                   c("Least-squares trend line" = "line", "Holt's method" = "holt",
                     "Moving average" = "ma")),
      conditionalPanel(sprintf("input['%s'] == 'holt'", ns("trend")),
        sliderInput(ns("alpha"), "alpha", 0.01, 1, 0.2, 0.01),
        sliderInput(ns("beta"), "beta", 0.01, 1, 0.1, 0.01)),
      conditionalPanel(sprintf("input['%s'] == 'ma'", ns("trend")),
        numericInput(ns("maN"), "MA order", 4, min = 1)),
      fc_common_inputs_ui(ns)
    ),
    mainPanel(width = 9,
      page_header("Seasonal decomposition using moving averages",
                  "Centered MA -> ratios -> seasonal factors -> deseasonalize -> forecast -> reseasonalize."),
      fc_results_ui(ns, list(
        tabPanel("Decomposition table", DT::DTOutput(ns("dtable"))),
        tabPanel("Seasonal factors", fluidRow(column(5, tableOutput(ns("ftable"))),
                                              column(7, plotOutput(ns("fplot"), height = "280px")))),
        tabPanel("Deseasonalized series", plotOutput(ns("dplot"), height = "300px")),
        tabPanel("Method", formula_box(
          p("1. Compute all N-period moving averages; if N is even, average adjacent pairs to center them."),
          p("2. Ratio = demand / centered MA = estimate of the seasonal factor."),
          p("3. Average like periods and norm them to add up to N: $$c_j \\leftarrow c_j \\cdot \\frac{N}{\\sum_i c_i}$$"),
          p("4. Deseasonalize: $$D_t / c_t$$, forecast it (trend line, Holt or MA), then multiply by the factor again.")))))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

seasonal_decomposition_server <- function(id, fc_data) {
  moduleServer(id, function(input, output, session) {
    output$series <- renderUI(helpText(icon("table"), sprintf(" Series: %s (n = %d)",
                                      fc_data()$name, length(fc_data()$D))))
    observeEvent(fc_data()$freq, {
      updateNumericInput(session, "N", value = fc_data()$freq)
      updateNumericInput(session, "maN", value = fc_data()$freq)
    })
    calc <- reactive({
      D <- fc_data()$D; N <- input$N
      validate(need(!is.na(N) && N >= 2 && length(D) >= 2 * N, "At least two seasons of data are needed."))
      fc_decomposition(D, N, input$h %||% N, input$fill, input$trend,
                       input$alpha, input$beta, input$maN %||% N)
    })
    res <- reactive({
      d <- fc_data(); r <- calc()
      list(D = d$D, labels = d$labels, fitted = r$fitted, future = r$future,
           from = input$from %||% 1, title = "Decomposition forecast", info = r$info)
    })
    output$dtable <- DT::renderDT({
      r <- calc(); d <- fc_data()
      dt_show(data.frame(t = seq_along(d$D), Demand = d$D, `Centered MA` = r$cma,
                         `Filled end` = ifelse(r$filled, "*", ""), Ratio = r$ratio,
                         Factor = r$factors[r$pos], Deseasonalized = r$deseas,
                         check.names = FALSE), digits = 3, pageLength = 15)
    })
    output$ftable <- renderTable(ts_factor_table(input$N, calc()$factors,
                                 data.frame(`Average ratio (before norming)` = calc()$factors_raw,
                                            check.names = FALSE)), digits = 4)
    output$fplot <- renderPlot(plot_factors(calc()$factors))
    output$dplot <- renderPlot({
      r <- calc(); n <- length(r$deseas)
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      plot(1:n, r$deseas, type = "b", pch = 19, col = pp_col["navy"], lwd = 2, las = 1,
           xlab = "Period", ylab = "Deseasonalized demand", main = "Deseasonalized series and its trend")
      lines(1:n, r$base_fit, col = pp_col["orange"], lwd = 2, lty = 2)
      grid(col = "grey85")
    })
    fc_results_server(output, res)
  })
}
