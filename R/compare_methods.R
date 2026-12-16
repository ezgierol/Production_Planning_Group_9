# =============================================================================
# Topic: Compare forecasting methods - extra module
# Nahmias, Chapter 2 (Section 2.11) - extra module
# Menu: Forecasting > Compare methods
#
# Every method is fitted with its best parameters and judged on the same periods.
#
# Needs: helpers.R, forecast_data.R, moving_average.R, exponential_smoothing.R, holt.R,
#        seasonal_factors.R, seasonal_decomposition.R, winters.R
# =============================================================================


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

compare_methods_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("series")),
      selectInput(ns("crit"), "Choose the parameters of every method by", c("MSE", "MAD", "MAPE")),
      numericInput(ns("N"), "Season length N", 4, min = 2),
      checkboxGroupInput(ns("methods"), "Methods",
                         c("Moving average", "Exponential smoothing", "Holt",
                           "Seasonal factors (simple)", "Decomposition", "Winters"),
                         selected = c("Moving average", "Exponential smoothing", "Holt",
                                      "Seasonal factors (simple)", "Decomposition", "Winters")),
      helpText("Every method is fitted with its best parameters, then all of them are judged on the same periods.")
    ),
    mainPanel(width = 9,
      page_header("Compare forecasting methods", "Which method fits this series best? Choose the method by the pattern in the data."),
      uiOutput(ns("best")),
      tableOutput(ns("table")),
      plotOutput(ns("plot"), height = "380px")
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

compare_methods_server <- function(id, fc_data) {
  moduleServer(id, function(input, output, session) {
    output$series <- renderUI(helpText(icon("table"), sprintf(" Series: %s (n = %d)",
                                      fc_data()$name, length(fc_data()$D))))
    observeEvent(fc_data()$freq, updateNumericInput(session, "N", value = fc_data()$freq))
    results <- reactive({
      D <- fc_data()$D; n <- length(D); N <- input$N; crit <- input$crit
      validate(need(n >= 6, "At least 6 observations are needed."))
      seasonal_ok <- n > 2 * N
      from <- if (seasonal_ok && any(c("Winters") %in% input$methods)) 2 * N + 1 else min(n - 1, 5)
      out <- list()
      withProgress(message = "Fitting methods", value = 0, {
        if ("Moving average" %in% input$methods) {
          sr <- fc_grid_search(function(p) fc_ma(D, p$N)$fitted,
                               data.frame(N = 1:max(1, min(from - 1, 12))), D, crit, from)
          out[[sprintf("MA(%d)", sr$best$N)]] <- fc_ma(D, sr$best$N)$fitted
        }
        incProgress(0.2)
        if ("Exponential smoothing" %in% input$methods) {
          l <- fc_regression_line(D, min(4, n)); F1 <- l$a + l$b
          sr <- fc_grid_search(function(p) fc_es(D, p$alpha, F1)$fitted,
                               data.frame(alpha = seq(0.01, 1, 0.01)), D, crit, from)
          out[[sprintf("ES(%.2f)", sr$best$alpha)]] <- fc_es(D, sr$best$alpha, F1)$fitted
        }
        incProgress(0.2)
        if ("Holt" %in% input$methods) {
          l <- fc_regression_line(D, min(4, n))
          g <- expand.grid(alpha = seq(0.05, 1, 0.05), beta = seq(0.05, 1, 0.05))
          sr <- fc_grid_search(function(p) fc_holt(D, p$alpha, p$beta, l$a, l$b)$fitted, g, D, crit, from)
          out[[sprintf("Holt(%.2f, %.2f)", sr$best$alpha, sr$best$beta)]] <-
            fc_holt(D, sr$best$alpha, sr$best$beta, l$a, l$b)$fitted
        }
        incProgress(0.2)
        if (seasonal_ok && "Seasonal factors (simple)" %in% input$methods)
          out[["Seasonal factors x mean"]] <- fc_seasonal_simple(D, N)$fitted
        if (seasonal_ok && "Decomposition" %in% input$methods)
          out[["Decomposition + trend line"]] <- fc_decomposition(D, N)$fitted
        incProgress(0.2)
        if (seasonal_ok && "Winters" %in% input$methods) {
          iv <- winters_init(D, N, 2)
          g <- expand.grid(alpha = seq(0.1, 1, 0.1), beta = seq(0.1, 1, 0.1), gamma = seq(0.1, 1, 0.1))
          sr <- fc_grid_search(function(p) fc_winters(D, N, p$alpha, p$beta, p$gamma, iv$S0, iv$G0,
                                                      iv$factors, 1, 2 * N + 1)$fitted, g, D, crit, from)
          b <- sr$best
          out[[sprintf("Winters(%.1f, %.1f, %.1f)", b$alpha, b$beta, b$gamma)]] <-
            fc_winters(D, N, b$alpha, b$beta, b$gamma, iv$S0, iv$G0, iv$factors, 1, 2 * N + 1)$fitted
        }
      })
      validate(need(length(out) > 0, "Select at least one method (seasonal methods need more than 2N observations)."))
      sel <- seq_len(n) >= from
      tab <- do.call(rbind, lapply(names(out), function(m) {
        e <- error_metrics(out[[m]][sel], D[sel])
        data.frame(Method = m, MAD = e$Value[1], MSE = e$Value[2], `MAPE (%)` = e$Value[3],
                   Bias = e$Value[4], check.names = FALSE)
      }))
      key <- switch(crit, MAD = "MAD", MSE = "MSE", MAPE = "MAPE (%)")
      tab <- tab[order(tab[[key]]), ]
      list(tab = tab, fits = out, from = from, key = key)
    })
    output$best <- renderUI({
      r <- results()
      summary_box(sprintf("Errors compared from period %d. Best method by %s: %s.",
                          r$from, input$crit, r$tab$Method[1]))
    })
    output$table <- renderTable(results()$tab, digits = 3, striped = TRUE, bordered = TRUE)
    output$plot <- renderPlot({
      r <- results(); D <- fc_data()$D; n <- length(D)
      cols <- c(pp_col["orange"], pp_col["teal"], pp_col["red"], pp_col["purple"],
                pp_col["gold"], pp_col["green"])
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      plot(1:n, D, type = "b", pch = 19, lwd = 3, col = pp_col["navy"], las = 1,
           ylim = range(c(D, unlist(r$fits)), na.rm = TRUE),
           xlab = "Period t", ylab = "Demand / forecast", main = "One-step forecasts of all methods")
      for (i in seq_along(r$fits)) lines(1:n, r$fits[[i]], col = cols[i], lwd = 2, lty = 2)
      abline(v = r$from - 0.5, lty = 3, col = pp_col["grey"])
      legend("topleft", bty = "n", lwd = 2, col = c(pp_col["navy"], cols[seq_along(r$fits)]),
             lty = c(1, rep(2, length(r$fits))), legend = c("Demand", names(r$fits)), cex = 0.85)
    })
  })
}
