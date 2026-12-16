# =============================================================================
# Topic: Aggregate planning by linear programming
# Nahmias, Chapter 3 (Section 3.5-3.6) - Assignment 3
# Menu: Aggregate Planning > Linear programming
#
# min sum (c_H H_t + c_F F_t + c_I I_t + c_R P_t + c_O O_t + c_U U_t + c_S S_t)
# (A) W_t = W_{t-1} + H_t - F_t  (B) P_t = K n_t W_t + O_t - U_t  (C) I_t = I_{t-1} + P_t + S_t - D_t
# Solved with lpSolve::lp()
#
# Needs: helpers.R, aggregate_data.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

# variables per period t (in this order): W H F P I O U S
ap_lp_vars <- c("W", "H", "F", "P", "I", "O", "U", "S")

ap_lp_model <- function(d, overtime = FALSE, idle = FALSE, subcon = FALSE,
                        no_fire = FALSE, ot_limit = NA) {
  T <- length(d$D); nv <- 8 * T
  v <- function(name, t) (t - 1) * 8 + match(name, ap_lp_vars)
  obj <- rep(c(0, d$cH, d$cF, d$cR, d$cI, d$cO, d$cU, d$cS), T)
  rows <- list(); dir <- c(); rhs <- c(); lab <- c()
  add <- function(coefs, dr, r, l) {
    row <- numeric(nv); for (k in names(coefs)) row[as.integer(k)] <- coefs[[k]]
    rows[[length(rows) + 1]] <<- row; dir <<- c(dir, dr); rhs <<- c(rhs, r); lab <<- c(lab, l)
  }
  cf <- function(...) { x <- list(...); setNames(x[seq(2, length(x), 2)], unlist(x[seq(1, length(x), 2)])) }
  for (t in 1:T) {
    # (A) W_t - W_{t-1} - H_t + F_t = 0
    if (t == 1) add(cf(v("W", t), 1, v("H", t), -1, v("F", t), 1), "=", d$W0, sprintf("(A) workforce, t=%d", t))
    else add(cf(v("W", t), 1, v("W", t - 1), -1, v("H", t), -1, v("F", t), 1), "=", 0, sprintf("(A) workforce, t=%d", t))
    # (B) P_t - K n_t W_t - O_t + U_t = 0
    add(cf(v("W", t), -d$Kn[t], v("P", t), 1, v("O", t), -1, v("U", t), 1), "=", 0,
        sprintf("(B) production, t=%d", t))
    # (C) I_t - I_{t-1} - P_t - S_t = -D_t
    if (t == 1) add(cf(v("P", t), 1, v("I", t), -1, v("S", t), 1), "=", d$D[t] - d$I0, sprintf("(C) inventory, t=%d", t))
    else add(cf(v("P", t), 1, v("I", t), -1, v("I", t - 1), 1, v("S", t), 1), "=", d$D[t], sprintf("(C) inventory, t=%d", t))
    if (!overtime) add(cf(v("O", t), 1), "=", 0, sprintf("no overtime, t=%d", t))
    if (!idle) add(cf(v("U", t), 1), "=", 0, sprintf("no idle time, t=%d", t))
    if (!subcon) add(cf(v("S", t), 1), "=", 0, sprintf("no subcontracting, t=%d", t))
    if (no_fire) add(cf(v("F", t), 1), "=", 0, sprintf("no firing, t=%d", t))
    if (overtime && !is.na(ot_limit) && ot_limit > 0)
      add(cf(v("O", t), 1, v("W", t), -ot_limit * d$Kn[t]), "<=", 0, sprintf("overtime limit, t=%d", t))
  }
  add(cf(v("I", T), 1), ">=", d$IT, "(E) ending inventory")
  list(obj = obj, A = do.call(rbind, rows), dir = dir, rhs = rhs, labels = lab,
       T = T, nv = nv, v = v)
}

# Write the constraints of one period with numbers (as in the LP model tab)
ap_lp_constraint_text <- function(m, t) {
  sel <- grepl(sprintf("t=%d$", t), m$labels)
  if (t == m$T) sel <- sel | m$labels == "(E) ending inventory"
  names_all <- paste0(rep(ap_lp_vars, m$T), rep(1:m$T, each = 8))
  lines <- sapply(which(sel), function(i) {
    a <- m$A[i, ]; nz <- which(abs(a) > 1e-12)
    terms <- sapply(seq_along(nz), function(k) {
      co <- a[nz[k]]; nm <- names_all[nz[k]]
      s <- if (co < 0) "- " else if (k > 1) "+ " else ""
      mag <- abs(co); num <- if (abs(mag - 1) < 1e-12) "" else paste0(format(round(mag, 4), nsmall = 0), " ")
      paste0(s, num, nm)
    })
    sprintf("%-26s %s %s %s", m$labels[i], paste(terms, collapse = " "),
            m$dir[i], format(round(m$rhs[i], 4), big.mark = ""))
  })
  paste(lines, collapse = "\n")
}

ap_lp_solve <- function(d, overtime = FALSE, idle = FALSE, subcon = FALSE,
                        no_fire = FALSE, integer = FALSE, ot_limit = NA, rp = TRUE) {
  m <- ap_lp_model(d, overtime, idle, subcon, no_fire, ot_limit)
  int_vec <- if (integer) sort(c(sapply(1:m$T, function(t) m$v("W", t)),
                                 sapply(1:m$T, function(t) m$v("H", t)),
                                 sapply(1:m$T, function(t) m$v("F", t)))) else NULL
  sol <- lpSolve::lp("min", m$obj, m$A, m$dir, m$rhs, int.vec = int_vec)
  if (sol$status != 0) return(list(status = sol$status, model = m))
  x <- matrix(sol$solution, nrow = 8, dimnames = list(ap_lp_vars, NULL))
  W <- x["W", ]; P <- x["P", ]; O <- x["O", ]; U <- x["U", ]; S <- x["S", ]
  lp_plan <- ap_build_plan(d, W, P, O, U, S,
                           name = if (integer) "Integer LP" else "LP solution")
  lp_plan$objective <- sol$objval
  # conservative rounding: round every W_t up, then rebuild the plan
  Wr <- ceiling(W - 1e-6)
  if (idle) {
    Pr <- round_prod(P, rp); Ur <- pmax(0, d$Kn * Wr + O - Pr)
  } else {
    Pr <- round_prod(d$Kn * Wr + O, rp); Ur <- rep(0, m$T)
  }
  rounded <- ap_build_plan(d, Wr, Pr, O, Ur, S, name = "Workers rounded up")
  list(status = 0, model = m, lp = lp_plan, rounded = rounded, objective = sol$objval,
       integer = integer)
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

linear_programming_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("data_info")),
      h4("Options"),
      checkboxInput(ns("ot"), "Allow overtime", FALSE),
      conditionalPanel(sprintf("input['%s']", ns("ot")),
        numericInput(ns("ot_limit"), "Max overtime as a share of regular production (0 = no limit)", 0,
                     min = 0, step = 0.05)),
      checkboxInput(ns("idle"), "Allow idle time", FALSE),
      checkboxInput(ns("sc"), "Allow subcontracting", FALSE),
      checkboxInput(ns("nofire"), "No firing allowed", FALSE),
      checkboxInput(ns("int"), "Whole number of workers (integer LP)", FALSE),
      checkboxInput(ns("rp"), "Round production to whole units in the rounded plan", TRUE),
      helpText("Overtime units cost c_R + c_O (c_R applies to all in-house production, as in the objective function).")
    ),
    mainPanel(width = 9,
      page_header("Aggregate planning by linear programming",
                  "Data, costs and productivity are entered on Aggregate Planning > Data."),
      tabsetPanel(
        tabPanel("Optimal plan",
          uiOutput(ns("status")),
          radioButtons(ns("show"), "Plan to show",
                       c("LP solution (workers may be fractional)" = "lp",
                         "Workers rounded up (whole workers)" = "rounded"),
                       selected = "rounded", inline = TRUE),
          fluidRow(column(5, h5("Total cost ($)"), tableOutput(ns("costs"))),
                   column(7, plotOutput(ns("cum"), height = "300px"))),
          h5("Plan"), DT::DTOutput(ns("plan")),
          plotOutput(ns("wplot"), height = "260px")),
        tabPanel("The LP model",
          withMathJax(
            h5("Minimise"),
            p("$$\\sum_{t=1}^{T} (c_H H_t + c_F F_t + c_I I_t + c_R P_t + c_O O_t + c_U U_t + c_S S_t)$$"),
            h5("subject to, for every period t:"),
            p("$$(A)\\; W_t = W_{t-1} + H_t - F_t \\qquad (B)\\; P_t = K n_t W_t + O_t - U_t \\qquad (C)\\; I_t = I_{t-1} + P_t + S_t - D_t$$"),
            p("$$(D)\\; \\text{all variables} \\ge 0 \\qquad (E)\\; W_0, I_0 \\text{ given}, \\; I_T \\ge \\text{target}$$")),
          uiOutput(ns("size")),
          uiOutput(ns("period_ui")),
          verbatimTextOutput(ns("constraints")))
      )
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

linear_programming_server <- function(id, ap_data, ap_store) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$data_info <- renderUI({
      d <- ap_data()
      helpText(icon("table"), sprintf(" %d periods, K = %s, W0 = %s, I0 = %s, I_T = %s.",
                                      length(d$D), fmt(d$K, 5), d$W0, d$I0, d$IT))
    })
    sol <- reactive({
      d <- ap_data()
      ap_lp_solve(d, input$ot, input$idle, input$sc, input$nofire, input$int,
                  if (isTRUE(input$ot_limit > 0)) input$ot_limit else NA, input$rp)
    })
    observe({ s <- sol(); if (s$status == 0) ap_store$lp <- if (s$integer) s$lp else s$rounded })

    output$status <- renderUI({
      s <- sol()
      if (s$status != 0) return(div(class = "alert alert-danger",
        "No feasible plan: the constraints cannot all be met (for example, no firing with too few periods, or a high ending inventory). Try allowing overtime or subcontracting."))
      if (s$integer) summary_box(sprintf("Integer LP optimum: %s (workers, hires and fires are whole numbers).",
                                         fmt_money(s$objective)))
      else summary_box(sprintf("LP optimum: %s | workers rounded up: %s (rounding adds %s)%s",
                               fmt_money(s$objective), fmt_money(s$rounded$total),
                               fmt_money(s$rounded$total - s$objective),
                               if (s$rounded$shortage) " - WARNING: shortage after rounding" else ""))
    })
    shown <- reactive({
      s <- sol(); req(s$status == 0)
      if (input$show == "lp" || s$integer) s$lp else s$rounded
    })
    output$costs <- renderTable({
      s <- sol(); req(s$status == 0)
      ct <- ap_cost_table(s$lp, s$rounded)
      names(ct)[2:3] <- c(s$lp$name, "Workers rounded up")
      ct[, 2:3] <- lapply(ct[, 2:3], fmt, d = 2); ct
    }, striped = TRUE, bordered = TRUE)
    output$plan <- DT::renderDT({
      pl <- shown()$plan
      keep <- c("Period", "Demand", "Days", "K n_t", "Workers", "Hired", "Fired", "Production")
      if (input$ot) keep <- c(keep, "Overtime")
      if (input$idle) keep <- c(keep, "Idle")
      if (input$sc) keep <- c(keep, "Subcontract")
      keep <- c(keep, "Inventory")
      df <- pl[, keep]
      tot <- df[1, ]; tot[] <- NA; tot$Period <- "Total"
      for (k in setdiff(keep, c("Period", "Days", "K n_t", "Workers"))) tot[[k]] <- sum(df[[k]])
      dt_show(rbind(df, tot), digits = 2, highlight_last = TRUE)
    })
    output$cum <- renderPlot({
      pl <- shown()$plan
      plot_cumulative(pl$Period, pl$`Cum. production`, pl$`Cum. demand`,
                      main = "Cumulative supply vs. cumulative demand", supply_lab = "Cum. supply (P + S)")
    })
    output$wplot <- renderPlot({
      pl <- shown()
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      b <- barplot(pl$W, names.arg = pl$plan$Period, col = pp_col["navy"], border = NA, las = 1,
                   ylim = c(0, max(pl$W) * 1.15), ylab = "Workers", main = "Workforce W_t")
      text(b, pl$W, fmt(pl$W, 2), pos = 3, cex = 0.85)
    })

    # ---- model tab ----
    output$size <- renderUI({
      m <- sol()$model
      p(sprintf("This model has %d variables (8 per period) and %d constraints, including the option constraints.",
                m$nv, nrow(m$A)))
    })
    output$period_ui <- renderUI({
      d <- ap_data()
      selectInput(ns("period"), "Show the constraints with numbers for period:",
                  setNames(seq_along(d$periods), d$periods))
    })
    output$constraints <- renderText({
      req(input$period)
      ap_lp_constraint_text(sol()$model, as.integer(input$period))
    })
  })
}
