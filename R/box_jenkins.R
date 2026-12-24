# =============================================================================
# Topic: Box-Jenkins models: AR, MA, ARMA, ARIMA
# Nahmias, Chapter 2 (Section 2.10) - Assignment 2
# Menu: Forecasting > Box-Jenkins (AR, MA, ARMA, ARIMA)
#
# r_k = sum (D_t - mean)(D_{t-k} - mean) / sum (D_t - mean)^2
# Box-Pierce Q = n sum r_k^2 ~ chi-square(h - m)
# Parameters are estimated by least squares (conditional sum of squares, method = "CSS")
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

fc_acf <- function(D, lag.max = 15) {
  n <- length(D); m <- mean(D); den <- sum((D - m)^2)
  sapply(1:lag.max, function(k) sum((D[(k + 1):n] - m) * (D[1:(n - k)] - m)) / den)
}

box_pierce <- function(r, n, h = length(r), m = 0) {
  Q <- n * sum(r[1:h]^2)
  df <- h - m
  list(Q = Q, df = df, p = if (df > 0) 1 - stats::pchisq(Q, df) else NA)
}

plot_corr <- function(r, n, main, ylab = "r_k") {
  k <- seq_along(r); bound <- 2 / sqrt(n)
  op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
  plot(k, r, type = "h", lwd = 6, lend = 1, ylim = range(-1, 1), las = 1,
       col = ifelse(abs(r) > bound, pp_col["orange"], pp_col["navy"]),
       xlab = "Lag k", ylab = ylab, main = main)
  abline(h = 0); abline(h = c(-bound, bound), lty = 2, col = pp_col["red"])
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

box_jenkins_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("series")),
      selectInput(ns("type"), "Model", c("AR(p)" = "AR", "MA(q)" = "MA",
                                          "ARMA(p, q)" = "ARMA", "ARIMA(p, d, q)" = "ARIMA"),
                  selected = "ARIMA"),
      checkboxInput(ns("log"), "Natural-log transform (non-constant variance)", FALSE),
      radioButtons(ns("mode"), "Orders",
                   c("Enter p and q manually" = "manual", "Search p and q for the lowest MSE" = "search")),
      fluidRow(
        column(4, conditionalPanel(sprintf("input['%s'] != 'MA' && input['%s'] == 'manual'", ns("type"), ns("mode")),
                                   numericInput(ns("p"), "p (AR)", 0, min = 0, max = 5))),
        column(4, conditionalPanel(sprintf("input['%s'] == 'ARIMA'", ns("type")),
                                   numericInput(ns("d"), "d (diff.)", 1, min = 0, max = 2))),
        column(4, conditionalPanel(sprintf("input['%s'] != 'AR' && input['%s'] == 'manual'", ns("type"), ns("mode")),
                                   numericInput(ns("q"), "q (MA)", 1, min = 0, max = 5)))),
      conditionalPanel(sprintf("input['%s'] == 'search'", ns("mode")),
        helpText("p and q from 0 to 2 are tried; d is the value you choose. All models are compared on the same periods.")),
      checkboxInput(ns("seasonal"), "Add a seasonal part (P, D, Q)s", FALSE),
      conditionalPanel(sprintf("input['%s']", ns("seasonal")),
        fluidRow(column(3, numericInput(ns("P"), "P", 0, min = 0, max = 2)),
                 column(3, numericInput(ns("Dd"), "D", 1, min = 0, max = 1)),
                 column(3, numericInput(ns("Q"), "Q", 1, min = 0, max = 2)),
                 column(3, numericInput(ns("s"), "s", 12, min = 2)))),
      checkboxInput(ns("mean"), "Include a constant (only when d = 0)", TRUE),
      numericInput(ns("lags"), "Lags in ACF / PACF", 15, min = 5, max = 40),
      numericInput(ns("h"), "Periods to forecast ahead", 6, min = 1)
    ),
    mainPanel(width = 9,
      page_header("Box-Jenkins models", "Identify with the ACF / PACF, estimate the parameters, check the residuals, forecast."),
      tabsetPanel(id = ns("main_tabs"),
        tabPanel("Data", series_input_ui(ns("data"))),
        tabPanel("1. Identification",
          uiOutput(ns("ident_text")),
          fluidRow(column(6, plotOutput(ns("acf"), height = "260px")),
                   column(6, plotOutput(ns("pacf"), height = "260px"))),
          plotOutput(ns("tplot"), height = "220px"),
          tableOutput(ns("acf_table"))),
        tabPanel("2. Parameter estimates",
          uiOutput(ns("model_text")),
          tableOutput(ns("coef")),
          helpText("R writes the MA part as + theta e(t-1); Nahmias writes - b e(t-1), so b = -theta."),
          conditionalPanel(sprintf("input['%s'] == 'search'", ns("mode")),
                           h5("Models compared"), tableOutput(ns("search_table")))),
        tabPanel("3. Forecasts", fc_results_ui(ns), h5("95% prediction intervals"),
                 tableOutput(ns("intervals"))),
        tabPanel("4. Residual check",
          uiOutput(ns("resid_text")),
          fluidRow(column(6, plotOutput(ns("racf"), height = "260px")),
                   column(6, plotOutput(ns("rplot"), height = "260px")))),
        tabPanel("Method", formula_box(
          p("AR(p): $$D_t = a_0 + a_1 D_{t-1} + \\dots + a_p D_{t-p} + \\varepsilon_t$$ ACF decays, PACF cuts off after p."),
          p("MA(q): $$D_t = b_0 - b_1\\varepsilon_{t-1} - \\dots - b_q \\varepsilon_{t-q} + \\varepsilon_t$$ ACF cuts off after q."),
          p("ARIMA(p, d, q): ARMA on the d-times differenced series $$\\nabla D_t = D_t - D_{t-1}$$"),
          p("Sample autocorrelation: $$r_k = \\frac{\\sum_{t=k+1}^{n}(D_t-\\bar D)(D_{t-k}-\\bar D)}{\\sum_{t=1}^{n}(D_t - \\bar D)^2}$$"),
          p("Box-Pierce: $$Q = n\\sum_{k=1}^{h} r_k^2 \\sim \\chi^2_{h-m}$$ (white noise if Q is small).")))
      )
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

box_jenkins_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fc_data <- series_input_server("data", parent = session, select = "1. Identification")
    output$series <- renderUI(series_info(fc_data()))

    x <- reactive({
      D <- fc_data()$D
      if (isTRUE(input$log)) {
        validate(need(all(D > 0), "The log transform needs positive data."))
        log(D)
      } else D
    })
    orders <- reactive({
      p <- if (input$type == "MA") 0 else (input$p %||% 0)
      q <- if (input$type == "AR") 0 else (input$q %||% 0)
      d <- if (input$type == "ARIMA") (input$d %||% 0) else 0
      c(p, d, q)
    })
    seas <- reactive({
      if (isTRUE(input$seasonal)) list(order = c(input$P %||% 0, input$Dd %||% 0, input$Q %||% 0),
                                       period = input$s %||% 12)
      else list(order = c(0, 0, 0), period = NA)
    })
    # differenced series used for identification
    xdiff <- reactive({
      z <- x(); d <- orders()[2]
      if (d > 0) z <- diff(z, differences = d)
      s <- seas(); if (s$order[2] > 0) z <- diff(z, lag = s$period, differences = s$order[2])
      z
    })
    fit_one <- function(z, ord, s, mean) {
      args <- list(x = z, order = ord, include.mean = mean && ord[2] == 0 && s$order[2] == 0,
                   method = "CSS")
      if (!is.na(s$period)) args$seasonal <- list(order = s$order, period = s$period)
      tryCatch(do.call(stats::arima, args), error = function(e) NULL)
    }
    model <- reactive({
      z <- x(); s <- seas()
      if (input$mode == "search") {
        d <- orders()[2]
        pset <- if (input$type == "MA") 0 else 0:2
        qset <- if (input$type == "AR") 0 else 0:2
        g <- expand.grid(p = pset, d = d, q = qset)
        if (input$type == "ARMA") g <- g[g$p > 0 & g$q > 0, ]
        if (input$type == "AR") g <- g[g$p > 0, ]
        if (input$type == "MA") g <- g[g$q > 0, ]
        fits <- lapply(seq_len(nrow(g)), function(i) fit_one(z, unlist(g[i, c("p", "d", "q")]), s, input$mean))
        ok <- !vapply(fits, is.null, logical(1))
        validate(need(any(ok), "No model could be estimated."))
        # same periods for every model: after the largest conditioning period
        start <- max(vapply(fits[ok], function(f) f$n.cond, numeric(1))) + 1
        D <- fc_data()$D; tr <- if (isTRUE(input$log)) exp else identity
        sel <- seq_along(D) >= start
        mse <- vapply(fits, function(f) {
          if (is.null(f)) return(Inf)
          fitted <- tr(z - as.numeric(stats::residuals(f)))
          metric_value(fitted[sel], D[sel], "MSE")
        }, numeric(1))
        b <- which.min(mse)
        tab <- data.frame(Model = sprintf("ARIMA(%d,%d,%d)", g$p, g$d, g$q), MSE = mse)
        tab <- tab[order(tab$MSE), ]
        list(fit = fits[[b]], order = unlist(g[b, c("p", "d", "q")]), table = tab, start = start)
      } else {
        f <- fit_one(z, orders(), s, input$mean)
        validate(need(!is.null(f), "The model could not be estimated - try smaller orders."))
        list(fit = f, order = orders(), table = NULL, start = f$n.cond + 1)
      }
    })

    # ---- identification ----
    output$ident_text <- renderUI({
      z <- xdiff(); r <- fc_acf(z, min(input$lags, length(z) - 1))
      bp <- box_pierce(r, length(z))
      summary_box(sprintf("Series after transform/differencing: n = %d. Box-Pierce Q = %s with %d df, p-value = %s -> %s",
                          length(z), fmt(bp$Q), bp$df, fmt(bp$p, 4),
                          ifelse(bp$p < 0.05, "autocorrelations are significant (not white noise).",
                                 "cannot reject white noise.")))
    })
    output$acf <- renderPlot({ z <- xdiff(); plot_corr(fc_acf(z, min(input$lags, length(z) - 1)), length(z), "ACF") })
    output$pacf <- renderPlot({
      z <- xdiff()
      pr <- as.numeric(stats::pacf(z, lag.max = min(input$lags, length(z) - 1), plot = FALSE)$acf)
      plot_corr(pr, length(z), "PACF", "partial r_k")
    })
    output$tplot <- renderPlot({
      z <- xdiff()
      op <- par(mar = c(4, 4.5, 2, 1)); on.exit(par(op))
      plot(z, type = "l", col = pp_col["navy"], lwd = 2, las = 1, xlab = "t", ylab = "value",
           main = "Series used for identification")
      abline(h = mean(z), lty = 2, col = pp_col["grey"])
    })
    output$acf_table <- renderTable({
      z <- xdiff(); k <- min(input$lags, length(z) - 1)
      r <- fc_acf(z, k)
      pr <- as.numeric(stats::pacf(z, lag.max = k, plot = FALSE)$acf)
      m <- rbind(`Lag k` = as.character(1:k), `r_k` = sprintf("%.3f", r), `Partial r_k` = sprintf("%.3f", pr))
      m
    }, rownames = TRUE, colnames = FALSE)

    # ---- estimates ----
    output$model_text <- renderUI({
      m <- model(); s <- seas()
      lbl <- sprintf("ARIMA(%d,%d,%d)", m$order[1], m$order[2], m$order[3])
      if (!is.na(s$period)) lbl <- paste0(lbl, sprintf("(%d,%d,%d)[%d]", s$order[1], s$order[2], s$order[3], s$period))
      summary_box(sprintf("%s%s, estimated by least squares: residual variance sigma^2 = %s.%s",
                          lbl, ifelse(isTRUE(input$log), " on ln(D)", ""), fmt(m$fit$sigma2, 4),
                          if (!is.null(m$table)) sprintf(" Chosen by the lowest MSE, all models compared from period %d.", m$start) else ""))
    })
    output$coef <- renderTable({
      f <- model()$fit
      validate(need(length(f$coef) > 0, "The model has no estimated parameters (pure differencing)."))
      se <- sqrt(diag(f$var.coef))
      nm <- names(f$coef)
      data.frame(Parameter = nm, Estimate = f$coef, `Std. error` = se,
                 `t value` = f$coef / se,
                 `Nahmias notation` = ifelse(grepl("^ma|^sma", nm), sprintf("b = %.4f", -f$coef),
                                      ifelse(grepl("^ar|^sar", nm), sprintf("a = %.4f", f$coef), "")),
                 check.names = FALSE)
    }, digits = 4)
    output$search_table <- renderTable({ m <- model(); req(m$table); head(m$table, 10) }, digits = 3)

    # ---- forecasts ----
    pred <- reactive({
      f <- model()$fit; h <- input$h %||% 6
      p <- stats::predict(f, n.ahead = h)
      fitted <- x() - as.numeric(stats::residuals(f))
      tr <- if (isTRUE(input$log)) exp else identity
      list(fitted = tr(fitted), future = tr(as.numeric(p$pred)),
           lo = tr(as.numeric(p$pred - 1.96 * p$se)), hi = tr(as.numeric(p$pred + 1.96 * p$se)))
    })
    res <- reactive({
      d <- fc_data(); p <- pred(); m <- model()
      list(D = d$D, labels = d$labels, fitted = p$fitted, future = p$future,
           from = m$start, title = "Box-Jenkins forecasts",
           info = sprintf("Errors start in period %d (the first %d observations are used by the differencing and the AR terms).",
                          m$start, m$start - 1))
    })
    fc_results_server(output, res)
    output$intervals <- renderTable({
      p <- pred(); n <- length(fc_data()$D)
      data.frame(Period = n + seq_along(p$future), Forecast = p$future,
                 `Lower 95%` = p$lo, `Upper 95%` = p$hi, check.names = FALSE)
    }, digits = 2)

    # ---- residuals ----
    resid <- reactive({
      m <- model(); r <- as.numeric(stats::residuals(m$fit))
      r[m$start:length(r)]
    })
    output$resid_text <- renderUI({
      r <- resid(); m <- model(); k <- min(input$lags, length(r) - 1)
      bp <- box_pierce(fc_acf(r, k), length(r), k, m = sum(m$order[c(1, 3)]) + sum(seas()$order[c(1, 3)]))
      summary_box(sprintf("Residual Box-Pierce Q = %s with %d df, p-value = %s -> %s", fmt(bp$Q), bp$df,
                          fmt(bp$p, 4), ifelse(isTRUE(bp$p > 0.05), "residuals look like white noise (model is adequate).",
                                               "patterns remain in the residuals; the model can be improved.")))
    })
    output$racf <- renderPlot({ r <- resid(); plot_corr(fc_acf(r, min(input$lags, length(r) - 1)), length(r), "Residual ACF") })
    output$rplot <- renderPlot({
      r <- resid()
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      plot(r, type = "h", col = pp_col["navy"], las = 1, xlab = "t", ylab = "residual", main = "Residuals")
      abline(h = 0)
    })
  })
}
