# =============================================================================
# Topic: Disaggregation with the square-root rule
# Nahmias, Chapter 3 (Section 3.9, Bitran & Hax) - Assignment 3
# Menu: Aggregate Planning > Disaggregation
#
# min sum K_j lambda_j / Y_j  s.t.  sum Y_j = X*,  a_j <= Y_j <= b_j
# Without bounds: Y_j = X* sqrt(K_j lambda_j) / sum sqrt(K_i lambda_i)
#
# Needs: helpers.R (plans come from heuristic_plans.R, linear_programming.R, transportation.R)
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

# min sum K_j lambda_j / Y_j  s.t. sum Y_j = X, a_j <= Y_j <= b_j
ap_sqrt_rule <- function(X, K, lambda, lo = NULL, hi = NULL) {
  J <- length(K)
  lo <- if (is.null(lo)) rep(0, J) else ifelse(is.na(lo), 0, lo)
  hi <- if (is.null(hi)) rep(Inf, J) else ifelse(is.na(hi) | hi <= 0, Inf, hi)
  s <- sqrt(K * lambda)
  if (sum(lo) > X + 1e-9) return(list(ok = FALSE, msg = "The lower bounds add up to more than X*."))
  if (sum(hi) < X - 1e-9) return(list(ok = FALSE, msg = "The upper bounds add up to less than X*."))
  Yf <- function(mu) pmin(pmax(s * mu, lo), hi)
  lo_mu <- 0; hi_mu <- 1
  while (sum(Yf(hi_mu)) < X && hi_mu < 1e12) hi_mu <- hi_mu * 2
  for (k in 1:200) {
    mid <- (lo_mu + hi_mu) / 2
    if (sum(Yf(mid)) < X) lo_mu <- mid else hi_mu <- mid
  }
  Y <- Yf(hi_mu)
  list(ok = TRUE, Y = Y, share_unbounded = s / sum(s), s = s,
       bound = ifelse(abs(Y - lo) < 1e-6 & lo > 0, "lower", ifelse(abs(Y - hi) < 1e-6, "upper", "")),
       setup_cost = sum(ifelse(Y > 0, K * lambda / Y, 0)))
}

ap_family_example <- data.frame(Family = c("Family A", "Family B", "Family C"),
                                `Setup cost K` = c(300, 500, 200),
                                `Annual demand` = c(6000, 3500, 8000),
                                `Lower bound` = c(0, 0, 0),
                                `Upper bound` = c(0, 0, 0), check.names = FALSE)


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

disaggregation_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      radioButtons(ns("source"), "Aggregate production X*",
                   c("Enter X* manually" = "manual",
                     "Every period of a plan" = "plan")),
      conditionalPanel(sprintf("input['%s'] == 'manual'", ns("source")),
        numericInput(ns("X"), "X* (aggregate units)", 2000, min = 0)),
      conditionalPanel(sprintf("input['%s'] == 'plan'", ns("source")),
        selectInput(ns("plan"), "Plan", c("LP (rounded)" = "lp", "Chase" = "chase", "Level" = "level",
                                          "Mixed" = "mixed", "Transportation" = "transport"))),
      helpText("Bounds: 0 in the upper bound column means no upper bound.")
    ),
    mainPanel(width = 9,
      page_header("Disaggregation", "Split the aggregate production among product families with the square-root rule."),
      h5("Product families"),
      edit_table_ui(ns("fam")),
      uiOutput(ns("text")),
      fluidRow(column(7, DT::DTOutput(ns("result"))), column(5, plotOutput(ns("pie"), height = "280px"))),
      conditionalPanel(sprintf("input['%s'] == 'plan'", ns("source")),
        h5("Family quantities in every period"), DT::DTOutput(ns("per_period"))),
      formula_box(p("$$\\min \\sum_j \\frac{K_j \\lambda_j}{Y_j} \\quad \\text{s.t.} \\sum_j Y_j = X^*, \\; a_j \\le Y_j \\le b_j \\quad \\Rightarrow \\quad Y_j = X^* \\frac{\\sqrt{K_j\\lambda_j}}{\\sum_i \\sqrt{K_i \\lambda_i}}$$"),
                  p("Holding costs are already included in the aggregate plan, so only the average setup cost is minimized. With bounds, families at a bound are fixed and the rest share the remainder in proportion to the square root."))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

disaggregation_server <- function(id, ap_store) {
  moduleServer(id, function(input, output, session) {
    fam <- edit_table_server("fam", ap_family_example)
    fam_data <- reactive({
      df <- fam()
      validate(need(ncol(df) >= 3, "The table needs Family, Setup cost K and Annual demand."))
      K <- parse_num(df[[2]]); lam <- parse_num(df[[3]])
      lo <- if (ncol(df) >= 4) parse_num(df[[4]]) else rep(0, nrow(df))
      hi <- if (ncol(df) >= 5) parse_num(df[[5]]) else rep(0, nrow(df))
      validate(need(all(!is.na(K)) && all(K > 0) && all(!is.na(lam)) && all(lam > 0),
                    "Setup costs and annual demands must be positive."))
      list(name = as.character(df[[1]]), K = K, lam = lam, lo = lo, hi = hi)
    })
    single <- reactive({
      f <- fam_data()
      X <- if (input$source == "manual") input$X else {
        pl <- ap_store[[input$plan]]
        validate(need(!is.null(pl), "Open the chosen plan's page first so that it is computed."))
        pl$P[1]
      }
      validate(need(isTRUE(X >= 0), "X* must be non-negative."))
      list(X = X, r = ap_sqrt_rule(X, f$K, f$lam, f$lo, f$hi))
    })
    output$text <- renderUI({
      s <- single()
      if (!s$r$ok) return(div(class = "alert alert-danger", s$r$msg))
      summary_box(sprintf("X* = %s%s. Average annual setup cost of this split = %s.",
                          fmt(s$X, 0), if (input$source == "plan") " (first period of the plan)" else "",
                          fmt_money(s$r$setup_cost)))
    })
    output$result <- DT::renderDT({
      s <- single(); f <- fam_data(); req(s$r$ok)
      dt_show(data.frame(Family = f$name, `K x lambda` = f$K * f$lam, `sqrt(K lambda)` = s$r$s,
                         `Share (no bounds)` = s$r$share_unbounded, `Y_j` = s$r$Y,
                         `Y_j rounded` = round(s$r$Y), `At bound` = s$r$bound, check.names = FALSE), 3)
    })
    output$pie <- renderPlot({
      s <- single(); f <- fam_data(); req(s$r$ok)
      op <- par(mar = c(1, 1, 2.5, 1)); on.exit(par(op))
      pie(pmax(s$r$Y, 0), labels = sprintf("%s\n%s", f$name, fmt(s$r$Y, 0)), border = "white",
          col = unname(pp_col[c("navy", "orange", "teal", "red", "purple", "gold", "green", "grey")])[seq_along(f$name)],
          main = "Split of X*")
    })
    output$per_period <- DT::renderDT({
      f <- fam_data(); pl <- ap_store[[input$plan]]
      validate(need(!is.null(pl), "Open the chosen plan's page first so that it is computed."))
      rows <- lapply(seq_along(pl$P), function(t) {
        r <- ap_sqrt_rule(pl$P[t], f$K, f$lam, f$lo, f$hi)
        if (!r$ok) rep(NA, length(f$name)) else round(r$Y)
      })
      M <- do.call(rbind, rows); colnames(M) <- f$name
      dt_show(data.frame(Period = pl$plan$Period, `Aggregate X*` = round(pl$P), M, check.names = FALSE), 0)
    })
  })
}
