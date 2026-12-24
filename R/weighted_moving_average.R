# =============================================================================
# Topic: Weighted moving average
# Nahmias, Chapter 2 - Assignment 2
# Menu: Forecasting > Weighted moving average
#
# F_t = w_1 D_{t-1} + w_2 D_{t-2} + ... + w_N D_{t-N},  sum of weights = 1
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

fc_wma <- function(D, w, h = 1) {
  w <- w / sum(w); N <- length(w); n <- length(D); F <- rep(NA_real_, n)
  if (N < n) for (t in (N + 1):n) F[t] <- sum(w * D[(t - 1):(t - N)])
  nxt <- sum(w * D[n:(n - N + 1)])
  list(fitted = F, future = rep(nxt, h), weights = w)
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

weighted_moving_average_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("series")),
      fc_param_mode_ui(ns),
      conditionalPanel(sprintf("input['%s'] == 'manual'", ns("mode")),
        textInput(ns("w"), "Weights, newest period first (comma separated)", "0.5, 0.3, 0.2"),
        helpText("Weights are scaled to add up to 1.")),
      conditionalPanel(sprintf("input['%s'] == 'search'", ns("mode")),
        numericInput(ns("Nmax"), "Largest N to try (at most n/2 is used)", 8, min = 2, step = 1),
        helpText("For every N the app tries linearly decreasing weights N, N-1, ..., 1 and exponentially decreasing weights.")),
      fc_common_inputs_ui(ns)
    ),
    mainPanel(width = 9,
      page_header("Weighted moving average", "Recent periods get larger weights than older ones."),
      tabsetPanel(id = ns("main_tabs"),
        tabPanel("Data", series_input_ui(ns("data"))),
        tabPanel("Results",
      fc_results_ui(ns, list(tabPanel("Method",
        formula_box(p("$$F_t = \\sum_{i=1}^{N} w_i D_{t-i}, \\qquad \\sum_i w_i = 1, \\; w_1 \\ge w_2 \\ge \\dots$$"),
                    p("Every time-series forecast is a weighted sum of past data; MA(N) uses equal weights 1/N."))),
        tabPanel("Weights", tableOutput(ns("wtable")))))))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

weighted_moving_average_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fc_data <- series_input_server("data", parent = session)
    output$series <- renderUI(series_info(fc_data()))
    weights <- reactive({
      d <- fc_data(); D <- d$D; n <- length(D)
      validate(need(n >= 3, "At least 3 observations are needed."))
      if (input$mode == "search") {
        Nmax <- ma_nmax(input$Nmax %||% 8, n)   # at most n/2 (see moving_average.R)
        cand <- list()
        for (N in 1:Nmax) {
          cand[[paste0("Linear N=", N)]] <- N:1
          cand[[paste0("Exponential N=", N)]] <- 0.5^(0:(N - 1))
        }
        vals <- sapply(cand, function(w) {
          v <- metric_value(fc_wma(D, w)$fitted[(Nmax + 1):n], D[(Nmax + 1):n], input$crit)
          if (is.na(v)) Inf else v
        })
        b <- which.min(vals)
        list(w = cand[[b]] / sum(cand[[b]]), from = Nmax + 1,
             info = sprintf("Best weights by %s: %s (%s = %s). N = 1 ... %d were tried (at most n/2) and all were judged on the same periods %d ... %d.",
                            input$crit, names(cand)[b], input$crit, fmt(vals[b], 3), Nmax, Nmax + 1, n))
      } else {
        w <- parse_num(strsplit(input$w, "[,;[:space:]]+")[[1]])
        w <- w[!is.na(w)]
        validate(need(length(w) >= 1 && all(w >= 0) && sum(w) > 0,
                      "Enter non-negative weights, e.g. 0.5, 0.3, 0.2"),
                 need(length(w) < n, "Too many weights for the data."))
        list(w = w / sum(w), info = NULL, from = 1)
      }
    })
    res <- reactive({
      d <- fc_data(); wt <- weights()
      r <- fc_wma(d$D, wt$w, input$h %||% 4)
      list(D = d$D, labels = d$labels, fitted = r$fitted, future = r$future,
           from = max(input$from %||% 1, wt$from),
           title = sprintf("Weighted moving average (N = %d)", length(wt$w)),
           info = if (is.null(wt$info)) sprintf("Weights (newest first): %s. Next forecast = %s.",
                                                paste(fmt(wt$w, 3), collapse = ", "), fmt(r$future[1]))
                  else wt$info)
    })
    output$wtable <- renderTable(data.frame(Lag = paste0("D(t-", seq_along(weights()$w), ")"),
                                            Weight = fmt(weights()$w, 4)))
    fc_results_server(output, res)
  })
}
