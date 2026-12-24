# =============================================================================
# Topic: Holt's method (double exponential smoothing)
# Nahmias, Chapter 2 - Assignment 2
# Menu: Forecasting > Holt's method
#
# S_t = alpha D_t + (1 - alpha)(S_{t-1} + G_{t-1})
# G_t = beta (S_t - S_{t-1}) + (1 - beta) G_{t-1}
# F_{t,t+tau} = S_t + tau G_t
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

fc_holt <- function(D, alpha, beta, S0, G0, h = 1) {
  n <- length(D); S <- G <- F <- numeric(n)
  Sp <- S0; Gp <- G0
  for (t in 1:n) {
    F[t] <- Sp + Gp
    S[t] <- alpha * D[t] + (1 - alpha) * (Sp + Gp)
    G[t] <- beta * (S[t] - Sp) + (1 - beta) * Gp
    Sp <- S[t]; Gp <- G[t]
  }
  list(fitted = F, future = S[n] + (1:h) * G[n], S = S, G = G)
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

holt_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("series")),
      fc_param_mode_ui(ns),
      conditionalPanel(sprintf("input['%s'] == 'manual'", ns("mode")),
        sliderInput(ns("alpha"), "alpha (level)", 0.01, 1, 0.1, step = 0.01),
        sliderInput(ns("beta"), "beta (trend)", 0.01, 1, 0.1, step = 0.01)),
      conditionalPanel(sprintf("input['%s'] == 'search'", ns("mode")),
        selectInput(ns("step"), "Grid step", c("0.05" = 0.05, "0.02" = 0.02, "0.1" = 0.1))),
      fc_init_ui(ns, slope = TRUE),
      fc_common_inputs_ui(ns)
    ),
    mainPanel(width = 9,
      page_header("Holt's method (double exponential smoothing)", "Trend series: smooth the intercept and the slope."),
      tabsetPanel(id = ns("main_tabs"),
        tabPanel("Data", series_input_ui(ns("data"))),
        tabPanel("Results",
      fc_results_ui(ns, list(
        tabPanel("Method",
          formula_box(
            p("$$S_t = \\alpha D_t + (1-\\alpha)(S_{t-1} + G_{t-1})$$"),
            p("$$G_t = \\beta (S_t - S_{t-1}) + (1-\\beta) G_{t-1}$$"),
            p("$$F_{t,t+\\tau} = S_t + \\tau G_t \\qquad \\text{one-step: } F_t = S_{t-1} + G_{t-1}$$"),
            p("S0 and G0 are the intercept and slope of a least-squares line on a baseline (or entered manually).")))))))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

holt_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fc_data <- series_input_server("data", parent = session)
    output$series <- renderUI(series_info(fc_data()))
    res <- reactive({
      d <- fc_data(); D <- d$D
      validate(need(length(D) >= 3, "At least 3 observations are needed."))
      if (input$init == "manual") {
        validate_inputs(list(`Level S0` = input$S0, `Slope G0` = input$G0), nonneg = FALSE)
        S0 <- input$S0; G0 <- input$G0
      } else {
        l <- fc_regression_line(D, input$k %||% 4); S0 <- l$a; G0 <- l$b
      }
      from <- input$from %||% 1; info <- NULL
      if (input$mode == "search") {
        st <- as.numeric(input$step %||% 0.05)
        g <- expand.grid(alpha = seq(st, 1, by = st), beta = seq(st, 1, by = st))
        sr <- fc_grid_search(function(p) fc_holt(D, p$alpha, p$beta, S0, G0)$fitted,
                             g, D, input$crit, from)
        alpha <- sr$best$alpha; beta <- sr$best$beta
        info <- fc_search_text(sr, input$crit)
      } else { alpha <- input$alpha; beta <- input$beta }
      r <- fc_holt(D, alpha, beta, S0, G0, input$h %||% 4)
      list(D = D, labels = d$labels, fitted = r$fitted, future = r$future, from = from,
           extra = data.frame(S_t = r$S, G_t = r$G),
           title = sprintf("Holt's method, alpha = %.2f, beta = %.2f", alpha, beta),
           info = paste(if (!is.null(info)) paste0(info, ". ") else "",
                        sprintf("S0 = %s, G0 = %s. Forecast made in period %d for period %d: S_n + G_n = %s.",
                                fmt(S0, 3), fmt(G0, 3), length(D), length(D) + 1, fmt(r$future[1]))))
    })
    fc_results_server(output, res)
  })
}
