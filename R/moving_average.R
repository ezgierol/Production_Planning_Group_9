# =============================================================================
# Topic: Forecasting with moving averages - MA(N)
# Nahmias, Chapter 2 - Assignment 2
# Menu: Forecasting > Moving average
#
# MA(N) forecast:  F_t = (D_{t-1} + D_{t-2} + ... + D_{t-N}) / N
# Forecast error:  e_t = F_t - D_t
# MAD = mean |e_t|,  MSE = mean e_t^2,  MAPE = mean |e_t / D_t| x 100
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

fc_ma <- function(D, N, h = 1) {
  n <- length(D); F <- rep(NA_real_, n)
  if (N >= 1 && N < n) for (t in (N + 1):n) F[t] <- mean(D[(t - N):(t - 1)])
  nxt <- mean(D[(n - N + 1):n])
  list(fitted = F, future = rep(nxt, h))
}

# The largest N tried is limited to half of the series length, so that every N
# is judged on at least n/2 periods.
ma_nmax <- function(nmax, n) max(1, min(nmax, floor(n / 2)))

# Tries every N = 1, 2, ..., Nmax.
# For a fair comparison, all N are evaluated over the SAME periods (Nmax+1 ... n).
moving_average_search <- function(D, Nmax) {
  n <- length(D); sel <- (Nmax + 1):n
  do.call(rbind, lapply(1:Nmax, function(N) {
    m <- error_metrics(fc_ma(D, N)$fitted[sel], D[sel])
    data.frame(N = N, MAD = m$Value[1], MSE = m$Value[2], MAPE = m$Value[3])
  }))
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

moving_average_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("series")),
      fc_param_mode_ui(ns),
      conditionalPanel(sprintf("input['%s'] == 'manual'", ns("mode")),
        numericInput(ns("N"), "Order N (number of periods averaged)", 3, min = 1, step = 1)),
      conditionalPanel(sprintf("input['%s'] == 'search'", ns("mode")),
        numericInput(ns("Nmax"), "Largest N to try (at most n/2 is used)", 12, min = 2, step = 1)),
      fc_common_inputs_ui(ns)
    ),
    mainPanel(width = 9,
      page_header("Moving average MA(N)", "Stationary series: the forecast is the mean of the N most recent observations."),
      tabsetPanel(id = ns("main_tabs"),
        tabPanel("Data", series_input_ui(ns("data"))),
        tabPanel("Results",
      fc_results_ui(ns, list(
        tabPanel("Comparison of all N values",
          helpText("Shown when 'Search for the best value' is selected. Every N is judged on the same periods (Nmax + 1 ... n)."),
          plotOutput(ns("n_plot"), height = "250px"), tableOutput(ns("n_table"))),
        tabPanel("Method",
        formula_box(
          p("$$F_t = \\frac{1}{N}\\sum_{i=t-N}^{t-1} D_i \\qquad F_{t+1} = F_t + \\frac{1}{N}(D_t - D_{t-N})$$"),
          p("Multi-step forecasts equal the one-step forecast (stationary model). A larger N gives a more stable forecast but a larger lag behind a trend."),
          p("Consistent exponential smoothing constant: $$\\alpha = \\frac{2}{N+1}$$")))))))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

moving_average_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fc_data <- series_input_server("data", parent = session)
    output$series <- renderUI(series_info(fc_data()))
    res <- reactive({
      d <- fc_data(); D <- d$D; n <- length(D)
      validate(need(n >= 3, "At least 3 observations are needed."))
      info <- NULL
      if (input$mode == "search") {
        Nmax <- ma_nmax(input$Nmax %||% 12, n)
        tab <- moving_average_search(D, Nmax)
        k <- switch(input$crit, MAD = "MAD", MSE = "MSE", MAPE = "MAPE")
        N <- tab$N[which.min(tab[[k]])]
        info <- sprintf("Best N by %s: N = %d (%s = %s). N = 1 ... %d were tried (at most n/2) and all were judged on the same periods %d ... %d.",
                        input$crit, N, input$crit, fmt(min(tab[[k]]), 3), Nmax, Nmax + 1, n)
      } else {
        N <- input$N
        validate(need(!is.na(N) && N >= 1 && N < n, "N must be between 1 and n - 1."))
      }
      r <- fc_ma(D, N, input$h %||% 4)
      list(D = D, labels = d$labels, fitted = r$fitted, future = r$future, N = N,
           from = if (input$mode == "search") max(input$from %||% 1, ma_nmax(input$Nmax %||% 12, n) + 1) else input$from %||% 1,
           title = sprintf("MA(%d) forecasts", N),
           info = if (is.null(info)) sprintf("MA(%d): next forecast = %s. Consistent alpha = 2/(N+1) = %s.",
                                             N, fmt(r$future[1]), fmt(2 / (N + 1), 3)) else info)
    })
    fc_results_server(output, res)

    # --- Comparison of all N values (search mode) ---------------------
    all_n <- reactive({
      validate(need(input$mode == "search", "Select 'Search for the best value' to compare all N values."))
      D <- fc_data()$D
      moving_average_search(D, ma_nmax(input$Nmax %||% 12, length(D)))
    })
    output$n_plot <- renderPlot({
      tab <- all_n(); k <- switch(input$crit, MAD = "MAD", MSE = "MSE", MAPE = "MAPE")
      best <- tab$N[which.min(tab[[k]])]
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      barplot(tab[[k]], names.arg = tab$N, border = NA, las = 1,
              col = ifelse(tab$N == best, pp_col["orange"], "#9DB4CF"),
              xlab = "N", ylab = k, main = paste0("Best N by ", k, " = ", best))
    })
    output$n_table <- renderTable(all_n(), digits = 3, striped = TRUE, bordered = TRUE)
  })
}
