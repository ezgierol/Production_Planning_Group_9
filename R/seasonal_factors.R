# =============================================================================
# Topic: Seasonal factors - simple (quick and dirty) method
# Nahmias, Chapter 2 (Section 2.9, Example 2.6) - Assignment 2
# Menu: Time Series > Seasonal factors (simple method)
#
# c_t = average of D_t / mean over like periods; the factors add up to N
# Forecast = sample mean x seasonal factor
#
# Needs: helpers.R, forecast_data.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

fc_seasonal_simple <- function(D, N, h = N) {
  n <- length(D); pos <- ((1:n) - 1) %% N + 1
  mu <- mean(D)
  ratio <- D / mu
  c_raw <- tapply(ratio, pos, mean)
  cfac <- as.numeric(c_raw) * N / sum(c_raw)
  fitted <- mu * cfac[pos]
  fpos <- ((n + 1:h) - 1) %% N + 1
  list(mean = mu, ratio = ratio, factors = cfac, fitted = fitted,
       future = mu * cfac[fpos], pos = pos)
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

seasonal_factors_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("series")),
      numericInput(ns("N"), "Season length N", 4, min = 2, step = 1),
      helpText("Season length is taken from the Data page; you can change it here."),
      fc_common_inputs_ui(ns)
    ),
    mainPanel(width = 9,
      page_header("Seasonal factors - simple method", "Stationary seasonal series (no trend): quick and dirty method of Example 2.6."),
      fc_results_ui(ns, list(
        tabPanel("Seasonal factors", fluidRow(column(5, tableOutput(ns("ftable"))),
                                              column(7, plotOutput(ns("fplot"), height = "280px")))),
        tabPanel("Method", formula_box(
          p("1. Compute the sample mean of all the data."),
          p("2. Divide each observation by the mean."),
          p("3. Average the ratios of like periods; the N factors add to N: $$\\sum_{t=1}^{N} c_t = N$$"),
          p("Forecast = sample mean x seasonal factor.")))))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

seasonal_factors_server <- function(id, fc_data) {
  moduleServer(id, function(input, output, session) {
    output$series <- renderUI(helpText(icon("table"), sprintf(" Series: %s (n = %d)",
                                      fc_data()$name, length(fc_data()$D))))
    observeEvent(fc_data()$freq, updateNumericInput(session, "N", value = fc_data()$freq))
    calc <- reactive({
      D <- fc_data()$D; N <- input$N
      validate(need(!is.na(N) && N >= 2 && length(D) >= 2 * N,
                    "At least two seasons of data are needed."))
      fc_seasonal_simple(D, N, input$h %||% N)
    })
    res <- reactive({
      d <- fc_data(); r <- calc()
      list(D = d$D, labels = d$labels, fitted = r$fitted, future = r$future,
           from = input$from %||% 1,
           extra = data.frame(`Season period` = r$pos, `D / mean` = r$ratio, check.names = FALSE),
           title = "Seasonal factors x mean",
           info = sprintf("Sample mean = %s. Factors: %s (sum = %s).", fmt(r$mean, 3),
                          paste(fmt(r$factors, 3), collapse = ", "), fmt(sum(r$factors), 2)))
    })
    output$ftable <- renderTable(ts_factor_table(input$N, calc()$factors,
                                 data.frame(Forecast = calc()$mean * calc()$factors)), digits = 3)
    output$fplot <- renderPlot(plot_factors(calc()$factors))
    fc_results_server(output, res)
  })
}
