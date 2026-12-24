# =============================================================================
# Topic: Winters' method (triple exponential smoothing)
# Nahmias, Chapter 2 (Section 2.9, Example 2.8) - Assignment 2
# Menu: Forecasting > Winters' method
#
# S_t = alpha D_t / c_{t-N} + (1 - alpha)(S_{t-1} + G_{t-1})
# G_t = beta (S_t - S_{t-1}) + (1 - beta) G_{t-1}
# c_t = gamma D_t / S_t + (1 - gamma) c_{t-N}
# F_{t,t+tau} = (S_t + tau G_t) c_{t+tau-N}
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

winters_init <- function(D, N, m = 2, method = "nahmias") {
  base <- D[1:(m * N)]
  if (method == "regression") {
    tt <- (-(m * N) + 1):0                    # baseline periods -mN+1 .. 0
    fit <- stats::lm(base ~ tt)
    S0 <- unname(coef(fit)[1]); G0 <- unname(coef(fit)[2])
    line <- S0 + G0 * tt
    V <- NA
  } else {
    V <- sapply(1:m, function(i) mean(base[((i - 1) * N + 1):(i * N)]))
    G0 <- (V[m] - V[1]) / ((m - 1) * N)
    S0 <- V[m] + G0 * (N - 1) / 2
    line <- unlist(lapply(1:m, function(i) V[i] - ((N + 1) / 2 - (1:N)) * G0))
  }
  c_init <- base / line
  c_avg <- sapply(1:N, function(j) mean(c_init[seq(j, m * N, by = N)]))
  c_norm <- c_avg * N / sum(c_avg)
  list(S0 = S0, G0 = G0, V = V, c_init = c_init, c_avg = c_avg, factors = c_norm)
}

fc_winters <- function(D, N, alpha, beta, gamma, S0, G0, factors, h = N,
                       start = 1, renorm = FALSE) {
  # start = first period that is updated (the periods before it are the baseline)
  n <- length(D)
  cvec <- rep(NA_real_, n + h + N)              # cvec[N + t] stores c_t (t from -N+1)
  idx <- function(t) t + N - (start - 1)        # map period t to position
  for (j in 1:N) cvec[idx(start - 1 - N + j)] <- factors[j]
  S <- G <- F <- rep(NA_real_, n)
  Sp <- S0; Gp <- G0
  if (start <= n) for (t in start:n) {
    F[t] <- (Sp + Gp) * cvec[idx(t - N)]
    S[t] <- alpha * D[t] / cvec[idx(t - N)] + (1 - alpha) * (Sp + Gp)
    G[t] <- beta * (S[t] - Sp) + (1 - beta) * Gp
    cvec[idx(t)] <- gamma * D[t] / S[t] + (1 - gamma) * cvec[idx(t - N)]
    if (renorm) {
      last <- idx((t - N + 1):t)
      cvec[last] <- cvec[last] * N / sum(cvec[last])
    }
    Sp <- S[t]; Gp <- G[t]
  }
  last_t <- max(start - 1, n)
  fut <- sapply(1:h, function(tau) {
    k <- ceiling(tau / N)                       # use factor from the last season
    (Sp + tau * Gp) * cvec[idx(last_t + tau - k * N)]
  })
  last_factors <- cvec[idx((last_t - N + 1):last_t)]
  c_out <- sapply(1:n, function(t) if (idx(t) >= 1) cvec[idx(t)] else NA_real_)
  list(fitted = F, future = fut, S = S, G = G,
       c = c_out, last_factors = last_factors, S_end = Sp, G_end = Gp)
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

winters_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("series")),
      numericInput(ns("N"), "Season length N", 4, min = 2, step = 1),
      numericInput(ns("m"), "Seasons used for initialization (baseline)", 2, min = 2, step = 1),
      h5("Initial values"),
      radioButtons(ns("init"), NULL,
                   c("Nahmias procedure (season averages)" = "nahmias",
                     "Fit a regression line on the baseline" = "regression",
                     "Enter manually" = "manual")),
      conditionalPanel(sprintf("input['%s'] == 'manual'", ns("init")),
        fluidRow(column(6, numericInput(ns("S0"), "S0", NA)),
                 column(6, numericInput(ns("G0"), "G0", NA))),
        textInput(ns("cman"), "Initial factors (comma separated, N values)", "", placeholder = "e.g. 0.6, 1.1, 1.4, 0.9")),
      hr(),
      fc_param_mode_ui(ns),
      conditionalPanel(sprintf("input['%s'] == 'manual'", ns("mode")),
        sliderInput(ns("alpha"), "alpha (level)", 0.01, 1, 0.2, 0.01),
        sliderInput(ns("beta"), "beta (trend)", 0.01, 1, 0.1, 0.01),
        sliderInput(ns("gamma"), "gamma (seasonal)", 0.01, 1, 0.1, 0.01)),
      conditionalPanel(sprintf("input['%s'] == 'search'", ns("mode")),
        selectInput(ns("step"), "Grid step", c("0.1" = 0.1, "0.05" = 0.05))),
      checkboxInput(ns("renorm"), "Re-norm the last N factors to sum to N after each update", FALSE),
      numericInput(ns("h"), "Periods to forecast ahead", 4, min = 1, step = 1)
    ),
    mainPanel(width = 9,
      page_header("Winters' method", "Triple exponential smoothing for series with trend and seasonality."),
      tabsetPanel(id = ns("main_tabs"),
        tabPanel("Data", series_input_ui(ns("data"))),
        tabPanel("Results",
      fc_results_ui(ns, list(
        tabPanel("Initialization", uiOutput(ns("init_text")), DT::DTOutput(ns("init_table"))),
        tabPanel("Updating (S, G, c)", DT::DTOutput(ns("upd_table"))),
        tabPanel("Seasonal factors", plotOutput(ns("fplot"), height = "280px")),
        tabPanel("Method", formula_box(
          p("$$S_t = \\alpha \\frac{D_t}{c_{t-N}} + (1-\\alpha)(S_{t-1} + G_{t-1})$$"),
          p("$$G_t = \\beta (S_t - S_{t-1}) + (1-\\beta) G_{t-1}$$"),
          p("$$c_t = \\gamma \\frac{D_t}{S_t} + (1-\\gamma) c_{t-N}$$"),
          p("$$F_{t,t+\\tau} = (S_t + \\tau G_t)\\, c_{t+\\tau-N}$$"),
          p("Initialization: $$V_i = \\text{mean of season } i, \\quad G_0 = \\frac{V_m - V_1}{(m-1)N}, \\quad S_0 = V_m + G_0\\frac{N-1}{2}$$"),
          p("$$c_t = \\frac{D_t}{V_i - \\left[\\frac{N+1}{2} - j\\right] G_0}$$ then average like periods and norm to N.")))))))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

winters_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fc_data <- series_input_server("data", parent = session)
    output$series <- renderUI(series_info(fc_data()))

    init <- reactive({
      D <- fc_data()$D; N <- input$N; m <- input$m
      validate(need(!is.na(N) && N >= 2 && !is.na(m) && m >= 2, "N and m must be at least 2."),
               need(length(D) > m * N, sprintf("Winters needs more than m x N = %d observations (the baseline plus at least one period to update). Choose a longer series on Forecasting > Data, e.g. the seasonal example.", m * N)))
      if (input$init == "manual") {
        validate_inputs(list(S0 = input$S0, G0 = input$G0), nonneg = FALSE)
        cf <- parse_num(strsplit(input$cman, "[,;[:space:]]+")[[1]]); cf <- cf[!is.na(cf)]
        validate(need(length(cf) == N, sprintf("Enter exactly N = %d factors.", N)))
        list(S0 = input$S0, G0 = input$G0, V = NA, c_init = NA, c_avg = cf,
             factors = cf * N / sum(cf), manual = TRUE)
      } else winters_init(D, N, m, input$init)
    })

    fit <- reactive({
      D <- fc_data()$D; N <- input$N; m <- input$m; iv <- init()
      start <- m * N + 1
      info <- NULL
      if (input$mode == "search") {
        st <- as.numeric(input$step %||% 0.1)
        g <- expand.grid(alpha = seq(st, 1, st), beta = seq(st, 1, st), gamma = seq(st, 1, st))
        sr <- fc_grid_search(function(p) fc_winters(D, N, p$alpha, p$beta, p$gamma, iv$S0, iv$G0,
                                                    iv$factors, 1, start, input$renorm)$fitted,
                             g, D, input$crit, start)
        a <- sr$best$alpha; b <- sr$best$beta; gm <- sr$best$gamma
        info <- fc_search_text(sr, input$crit)
      } else { a <- input$alpha; b <- input$beta; gm <- input$gamma }
      r <- fc_winters(D, N, a, b, gm, iv$S0, iv$G0, iv$factors, input$h %||% N, start, input$renorm)
      r$alpha <- a; r$beta <- b; r$gamma <- gm; r$start <- start; r$info <- info
      r
    })

    res <- reactive({
      d <- fc_data(); r <- fit()
      list(D = d$D, labels = d$labels, fitted = r$fitted, future = r$future, from = r$start,
           extra = data.frame(S_t = r$S, G_t = r$G, c_t = r$c),
           title = sprintf("Winters (alpha = %.2f, beta = %.2f, gamma = %.2f)", r$alpha, r$beta, r$gamma),
           info = paste(if (!is.null(r$info)) paste0(r$info, ". ") else "",
                        sprintf("Periods 1-%d are the baseline; updating starts in period %d. Next forecast = %s.",
                                r$start - 1, r$start, fmt(r$future[1]))))
    })

    output$init_text <- renderUI({
      iv <- init()
      txt <- if (!is.null(iv$manual)) sprintf("Manual: S0 = %s, G0 = %s", fmt(iv$S0, 3), fmt(iv$G0, 4))
             else if (all(is.na(iv$V))) sprintf("Regression on the baseline: S0 = %s, G0 = %s", fmt(iv$S0, 3), fmt(iv$G0, 4))
             else sprintf("Season means V = %s; G0 = %s; S0 = %s", paste(fmt(iv$V, 3), collapse = ", "),
                          fmt(iv$G0, 4), fmt(iv$S0, 3))
      summary_box(txt)
    })
    output$init_table <- DT::renderDT({
      iv <- init(); N <- input$N
      df <- data.frame(`Season period j` = 1:N, `Averaged factor` = iv$c_avg,
                       `Normed factor (sum = N)` = iv$factors, check.names = FALSE)
      if (length(iv$c_init) > 1) {
        m <- length(iv$c_init) / N
        for (i in 1:m) df[[paste("Season", i, "ratio")]] <- iv$c_init[((i - 1) * N + 1):(i * N)]
      }
      dt_show(df, digits = 4)
    })
    output$upd_table <- DT::renderDT({
      r <- fit(); D <- fc_data()$D
      dt_show(data.frame(t = seq_along(D), Demand = D, Forecast = r$fitted,
                         S_t = r$S, G_t = r$G, c_t = r$c), digits = 4, pageLength = 15)
    })
    output$fplot <- renderPlot(plot_factors(fit()$last_factors))
    fc_results_server(output, res)
  })
}
