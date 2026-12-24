# =============================================================================
# Topic: Simple exponential smoothing
# Nahmias, Chapter 2 - Assignment 2
# Menu: Forecasting > Exponential smoothing
#
# F_t = alpha D_{t-1} + (1 - alpha) F_{t-1} = F_{t-1} - alpha e_{t-1}
# Consistent MA order: N = (2 - alpha) / alpha
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

fc_es <- function(D, alpha, F1, h = 1) {
  n <- length(D); F <- numeric(n); F[1] <- F1
  if (n > 1) for (t in 2:n) F[t] <- alpha * D[t - 1] + (1 - alpha) * F[t - 1]
  nxt <- alpha * D[n] + (1 - alpha) * F[n]
  list(fitted = F, future = rep(nxt, h))
}

fc_es_initial <- function(input, D) {
  k <- min(max(2, input$k %||% 4), length(D))
  switch(input$init,
         regression = { l <- fc_regression_line(D, k); l$a + l$b },
         average = mean(D[1:k]),
         first = D[1],
         manual = { validate_inputs(list(`Initial forecast F1` = input$F1), nonneg = FALSE); input$F1 })
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

exponential_smoothing_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("series")),
      fc_param_mode_ui(ns),
      conditionalPanel(sprintf("input['%s'] == 'manual'", ns("mode")),
        sliderInput(ns("alpha"), "Smoothing constant alpha", 0.01, 1, 0.1, step = 0.01)),
      fc_init_ui(ns, slope = FALSE),
      fc_common_inputs_ui(ns)
    ),
    mainPanel(width = 9,
      page_header("Simple exponential smoothing", "Weight alpha on the newest demand and 1 - alpha on the last forecast."),
      tabsetPanel(id = ns("main_tabs"),
        tabPanel("Data", series_input_ui(ns("data"))),
        tabPanel("Results",
      fc_results_ui(ns, list(tabPanel("Method",
        formula_box(
          p("$$F_t = \\alpha D_{t-1} + (1-\\alpha) F_{t-1} = F_{t-1} - \\alpha e_{t-1}$$"),
          p("$$F_t = \\sum_{i=0}^{\\infty} \\alpha(1-\\alpha)^i D_{t-i-1}$$"),
          p("For production planning alpha between 0.1 and 0.2 gives stable forecasts (Brown). Consistent MA order: $$N = \\frac{2-\\alpha}{\\alpha}$$"),
          p("Error standard deviation (stationary model): $$\\sigma_e = \\sigma\\sqrt{\\frac{2}{2-\\alpha}}$$")))))))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

exponential_smoothing_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fc_data <- series_input_server("data", parent = session)
    output$series <- renderUI(series_info(fc_data()))
    res <- reactive({
      d <- fc_data(); D <- d$D
      validate(need(length(D) >= 2, "At least 2 observations are needed."))
      F1 <- fc_es_initial(input, D)
      from <- input$from %||% 1
      info <- NULL
      if (input$mode == "search") {
        sr <- fc_grid_search(function(p) fc_es(D, p$alpha, F1)$fitted,
                             data.frame(alpha = seq(0.01, 1, by = 0.01)), D, input$crit, from)
        alpha <- sr$best$alpha
        info <- fc_search_text(sr, input$crit)
      } else alpha <- input$alpha
      r <- fc_es(D, alpha, F1, input$h %||% 4)
      list(D = D, labels = d$labels, fitted = r$fitted, future = r$future, from = from,
           title = sprintf("Exponential smoothing, alpha = %.2f", alpha),
           info = paste(if (!is.null(info)) paste0(info, ". ") else "",
                        sprintf("F1 = %s; next forecast = %s; consistent MA order N = %s.",
                                fmt(F1), fmt(r$future[1]), fmt((2 - alpha) / alpha, 1))))
    })
    fc_results_server(output, res)
  })
}
