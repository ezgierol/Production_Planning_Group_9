# =============================================================================
# Topic: Transportation method for aggregate planning
# Nahmias, Chapter 3 (Bowman's transportation formulation) - Assignment 3
# Menu: Aggregate Planning > Transportation method
#
# Sources: initial inventory, regular time, overtime, subcontracting of every period
# Cell cost = production cost + c_I (j - i); back orders (j < i) cost M
# North-west corner start and cheapest cell first; no feasible plan if the cumulative capacity is short
# Workers = regular production / (K n_t), starting from W0; rounded-up workers shown next to the plan
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

# cap: data.frame with Regular, Overtime, Subcontract capacity per period
ap_transport_setup <- function(d, cap, use_ot = TRUE, use_sc = TRUE, M = 1e6) {
  T <- length(d$D)
  src <- data.frame(name = character(), period = integer(), type = character(),
                    cost = numeric(), cap = numeric(), stringsAsFactors = FALSE)
  if (d$I0 > 0) src[nrow(src) + 1, ] <- list("Initial inventory", 0L, "Inventory", 0, d$I0)
  for (t in 1:T) {
    src[nrow(src) + 1, ] <- list(paste(d$periods[t], "regular"), t, "Regular", d$cR, cap$Regular[t])
    if (use_ot) src[nrow(src) + 1, ] <- list(paste(d$periods[t], "overtime"), t, "Overtime", d$cR + d$cO, cap$Overtime[t])
    if (use_sc) src[nrow(src) + 1, ] <- list(paste(d$periods[t], "subcontract"), t, "Subcontract", d$cS, cap$Subcontract[t])
  }
  dem <- d$D; dem[T] <- dem[T] + d$IT
  C <- matrix(M, nrow(src), T)
  for (i in seq_len(nrow(src))) for (j in 1:T) {
    p <- src$period[i]
    if (p == 0) C[i, j] <- d$cI * (j - 1)
    else if (j >= p) C[i, j] <- src$cost[i] + d$cI * (j - p)
  }
  excess <- sum(src$cap) - sum(dem)
  # back orders are not allowed: the capacity available up to every period
  # (starting inventory + all sources of periods 1..t) must cover the demand up to t
  cum_supply <- d$I0 + cumsum(sapply(1:T, function(t) sum(src$cap[src$period == t])))
  cum_demand <- cumsum(dem)
  short <- pmax(0, cum_demand - cum_supply)
  list(src = src, dem = dem, C = C, excess = excess, M = M, T = T,
       cum_supply = cum_supply, cum_demand = cum_demand, short = short,
       feasible = all(short <= 1e-9))
}

# North-west corner starting solution (dummy column = unused capacity, last)
ap_transport_nw <- function(tp) {
  supply <- tp$src$cap; demand <- c(tp$dem, max(0, tp$excess))
  X <- matrix(0, length(supply), length(demand)); i <- 1; j <- 1
  while (i <= length(supply) && j <= length(demand)) {
    q <- min(supply[i], demand[j]); X[i, j] <- q
    supply[i] <- supply[i] - q; demand[j] <- demand[j] - q
    if (supply[i] <= 1e-9) i <- i + 1 else j <- j + 1
  }
  X
}

# Cheapest cell first (least-cost method); the dummy column is filled last
ap_transport_leastcost <- function(tp) {
  supply <- tp$src$cap; demand <- tp$dem; T <- tp$T
  X <- matrix(0, length(supply), T + 1)
  repeat {
    avail <- outer(supply > 1e-9, demand > 1e-9) * 1
    if (sum(avail) == 0) break
    Cm <- tp$C; Cm[avail == 0] <- Inf
    best <- which(Cm == min(Cm), arr.ind = TRUE)
    best <- best[order(best[, 2], best[, 1]), , drop = FALSE][1, ]   # ties: earliest period
    i <- best[1]; j <- best[2]
    q <- min(supply[i], demand[j]); X[i, j] <- X[i, j] + q
    supply[i] <- supply[i] - q; demand[j] <- demand[j] - q
  }
  X[, T + 1] <- supply
  X
}

ap_transport_cost <- function(tp, X) sum(X[, 1:tp$T] * tp$C)

# Turn an allocation into a production plan.
# Workers_t = regular-time production_t / (K n_t), starting from W0.
# The plan with workers rounded up keeps the same production (the extra capacity is idle).
ap_transport_plan <- function(d, tp, X, name) {
  T <- tp$T
  used <- rowSums(X[, 1:T, drop = FALSE])
  by_type <- function(type) sapply(1:T, function(t) sum(used[tp$src$period == t & tp$src$type == type]))
  R <- by_type("Regular"); O <- by_type("Overtime"); S <- by_type("Subcontract")
  P <- R + O
  I <- d$I0 + cumsum(P + S - d$D)
  workforce <- function(W) {
    Wprev <- c(d$W0, W[-T])
    list(W = W, H = pmax(0, W - Wprev), F = pmax(0, Wprev - W))
  }
  wf <- workforce(R / d$Kn)
  wr <- workforce(ceiling(wf$W - 1e-6))
  cost_of <- function(w) c(Hiring = d$cH * sum(w$H), Firing = d$cF * sum(w$F),
                           `Regular time` = d$cR * sum(R), Overtime = (d$cR + d$cO) * sum(O),
                           Subcontracting = d$cS * sum(S), Holding = d$cI * sum(pmax(I, 0)))
  plan <- data.frame(Period = d$periods, Demand = d$D, `Regular time` = R, Overtime = O,
                     Subcontract = S, `Total supply` = P + S, Inventory = I,
                     Workers = wf$W, Hired = wf$H, Fired = wf$F,
                     `Workers (rounded up)` = wr$W, `Hired (rounded)` = wr$H, `Fired (rounded)` = wr$F,
                     `Cum. production` = d$I0 + cumsum(P + S),
                     `Cum. demand` = cumsum(d$D) + c(rep(0, T - 1), d$IT), check.names = FALSE)
  costs <- cost_of(wf); costs_r <- cost_of(wr)
  list(name = name, plan = plan, costs = costs, total = sum(costs),
       costs_rounded = costs_r, total_rounded = sum(costs_r),
       fractional = any(abs(wf$W - round(wf$W)) > 1e-6), P = P + S, I = I,
       uses_M = any(X[, 1:T] > 1e-9 & tp$C >= tp$M))
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

transportation_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("data_info")),
      checkboxInput(ns("use_ot"), "Overtime as a source", TRUE),
      checkboxInput(ns("use_sc"), "Subcontracting as a source", TRUE),
      h5("Fill the capacity table (optional)"),
      radioButtons(ns("wbase"), "Workforce for regular-time capacity",
                   c("Starting workforce W0" = "w0", "Constant (level) workforce" = "level",
                     "Enter a number" = "manual")),
      conditionalPanel(sprintf("input['%s'] == 'manual'", ns("wbase")),
        numericInput(ns("wman"), "Workers", NA, min = 0)),
      numericInput(ns("ot_share"), "Overtime capacity = share of regular capacity", NA, min = 0, step = 0.05),
      numericInput(ns("sc_cap"), "Subcontracting capacity per period", NA, min = 0),
      actionButton(ns("fill"), "Fill the capacity table", icon = icon("arrows-rotate"),
                   class = "btn-sm"),
      helpText("Or type / upload the capacities on the Capacities tab (columns Period, Regular, Overtime, Subcontract). Unit costs come from the Data tab: regular c_R, overtime c_R + c_O, subcontract c_S, holding c_I per period.")
    ),
    mainPanel(width = 9,
      page_header("Transportation method", "Bowman's transportation formulation of the aggregate planning problem."),
      tabsetPanel(id = ns("main_tabs"),
        tabPanel("Data", ap_data_ui(ns("data"), c("cH", "cF", "cI", "cR", "cO", "cS"))),
        tabPanel("Capacities", h5("Capacity of each source (units per period)"),
                 edit_table_ui(ns("cap"), rows = FALSE)),
        tabPanel("North-west corner", uiOutput(ns("feas_nw")), uiOutput(ns("nw_text")), DT::DTOutput(ns("nw_tab")),
                 fluidRow(column(5, tableOutput(ns("nw_costs"))), column(7, plotOutput(ns("nw_cum"), height = "280px"))),
                 DT::DTOutput(ns("nw_plan"))),
        tabPanel("Optimal (cheapest cell first)", uiOutput(ns("feas_lc")), uiOutput(ns("lc_text")), DT::DTOutput(ns("lc_tab")),
                 fluidRow(column(5, tableOutput(ns("lc_costs"))), column(7, plotOutput(ns("lc_cum"), height = "280px"))),
                 DT::DTOutput(ns("lc_plan"))),
        tabPanel("Cost table", helpText("Cost of one unit from each source (row) for each period (column). M = not allowed (back order)."),
                 DT::DTOutput(ns("cost_tab"))),
        tabPanel("Method", formula_box(
          p("Cell cost = production cost of the source + $$c_I \\times (j - i)$$ for holding from period i to period j."),
          p("North-west corner: start in the top-left cell, ship as much as possible, move right when the column is full or down when the row is empty."),
          p("Cheapest cell first: repeatedly fill the cheapest available cell. Because units cannot be back-ordered, the cost table has a special structure and this gives the optimal plan."),
          p("A plan exists only if the capacity up to every period (starting inventory + sources of periods 1..t) covers the demand up to that period."),
          p("Workers: $$W_t = \\frac{\\text{regular-time production}_t}{K n_t}$$ starting from W0; fractional workers are rounded up.")))
      )
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

transportation_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    apd <- ap_data_server("data", costs = c("cH", "cF", "cI", "cR", "cO", "cS"), with_periods = TRUE)
    ap_data <- apd$data
    output$data_info <- renderUI({
      d <- ap_data()
      helpText(icon("table"), sprintf(" %d periods, c_R = %s, c_O = %s, c_S = %s, c_I = %s.",
                                      length(d$D), d$cR, d$cO, d$cS, d$cI))
    })
    cap_cols <- c("Period", "Regular", "Overtime", "Subcontract")
    cap <- edit_table_server("cap", empty_table(cap_cols))
    # one row per period: rebuilt when the periods change, keeping the values already entered
    observeEvent(apd$periods(), {
      per <- apd$periods(); old <- cap()
      new <- data.frame(Period = per, Regular = NA_real_, Overtime = NA_real_, Subcontract = NA_real_,
                        stringsAsFactors = FALSE)
      if (ncol(old) >= 4) {
        k <- match(per, as.character(old[[1]]))
        for (j in 2:4) new[[j]][!is.na(k)] <- parse_num(old[[j]][k[!is.na(k)]])
      }
      cap(new)
    })
    observeEvent(input$fill, {
      d <- tryCatch(ap_data(), error = function(e) NULL)
      if (is.null(d)) { showNotification("Complete the Data tab first.", type = "warning"); return() }
      W <- switch(input$wbase, w0 = d$W0, level = ceiling(max(cumsum(ap_net_demand(d)) / cumsum(d$Kn)) - 1e-9),
                  manual = input$wman)
      if (is.null(W) || is.na(W)) { showNotification("Enter the number of workers.", type = "warning"); return() }
      reg <- round(W * d$Kn)
      cap(data.frame(Period = d$periods, Regular = reg,
                     Overtime = if (is.na(input$ot_share)) NA_real_ else round(reg * input$ot_share),
                     Subcontract = if (is.na(input$sc_cap)) NA_real_ else input$sc_cap,
                     stringsAsFactors = FALSE))
    })

    tp <- reactive({
      d <- ap_data(); cp <- cap()
      need_cols <- c("Regular", if (input$use_ot) "Overtime", if (input$use_sc) "Subcontract")
      validate(need(ncol(cp) >= 4, "The capacity table needs the columns Period, Regular, Overtime, Subcontract."),
               need(nrow(cp) == length(d$D), "The capacity table must have one row per period."))
      names(cp)[1:4] <- cap_cols
      validate_table(cp, need_cols)
      cp$Regular <- parse_num(cp$Regular)
      cp$Overtime <- if (input$use_ot) parse_num(cp$Overtime) else 0
      cp$Subcontract <- if (input$use_sc) parse_num(cp$Subcontract) else 0
      validate(need(all(unlist(cp[, need_cols]) >= 0), "Capacities cannot be negative."))
      ap_transport_setup(d, cp, input$use_ot, input$use_sc)
    })
    # no feasible plan: the cumulative capacity is short in some period
    feasible <- reactive({
      t <- tp(); d <- ap_data()
      k <- which(t$short > 1e-9)
      validate(need(length(k) == 0, sprintf(
        "No feasible plan: back orders are not allowed and the capacity is too small. Cumulative capacity (incl. starting inventory) is short in %s. Increase the capacities.",
        paste(sprintf("%s by %s units", d$periods[k], fmt(t$short[k], 0)), collapse = ", "))))
      t
    })
    output$feas_nw <- renderUI({ feasible(); NULL })
    output$feas_lc <- renderUI({ feasible(); NULL })

    show_tableau <- function(t, X) {
      d <- ap_data(); T <- t$T
      cells <- matrix("", nrow(X), T + 1)
      for (i in 1:nrow(X)) for (j in 1:(T + 1)) {
        cst <- if (j <= T) { if (t$C[i, j] >= t$M) "M" else fmt(t$C[i, j], 0) } else "0"
        cells[i, j] <- if (X[i, j] > 1e-9) sprintf("<b>%s</b> <small>(%s)</small>", fmt(X[i, j], 0), cst)
                       else sprintf("<small style='color:#aaa'>(%s)</small>", cst)
      }
      df <- data.frame(Source = t$src$name, cells, Capacity = fmt(t$src$cap, 0), check.names = FALSE)
      names(df)[2:(T + 2)] <- c(d$periods, "Unused")
      df <- rbind(df, c("Demand", fmt(t$dem, 0), fmt(max(0, t$excess), 0), ""))
      DT::datatable(df, escape = FALSE, rownames = FALSE, selection = "none", class = "compact cell-border",
                    options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))
    }
    nw <- reactive({ t <- feasible(); X <- ap_transport_nw(t); list(X = X, plan = ap_transport_plan(ap_data(), t, X, "North-west corner")) })
    lc <- reactive({ t <- feasible(); X <- ap_transport_leastcost(t); list(X = X, plan = ap_transport_plan(ap_data(), t, X, "Cheapest cell first")) })

    plan_outputs <- function(prefix, res) {
      output[[paste0(prefix, "_tab")]] <- DT::renderDT(show_tableau(tp(), res()$X))
      output[[paste0(prefix, "_costs")]] <- renderTable({
        pl <- res()$plan
        df <- data.frame(`Cost item` = c(names(pl$costs), "TOTAL"), `Cost ($)` = fmt(c(pl$costs, pl$total)),
                         check.names = FALSE)
        if (pl$fractional) df$`Workers rounded up ($)` <- fmt(c(pl$costs_rounded, pl$total_rounded))
        df
      }, striped = TRUE, bordered = TRUE)
      output[[paste0(prefix, "_cum")]] <- renderPlot({
        pl <- res()$plan$plan
        plot_cumulative(pl$Period, pl$`Cum. production`, pl$`Cum. demand`)
      })
      output[[paste0(prefix, "_plan")]] <- DT::renderDT({
        pl <- res()$plan
        cols <- c("Period", "Demand", "Regular time", "Overtime", "Subcontract", "Total supply", "Inventory",
                  "Workers", "Hired", "Fired")
        if (pl$fractional) cols <- c(cols, "Workers (rounded up)", "Hired (rounded)", "Fired (rounded)")
        dt_show(pl$plan[, cols], 2)
      })
    }
    plan_outputs("nw", nw); plan_outputs("lc", lc)

    output$nw_text <- renderUI({
      pl <- nw()$plan; t <- feasible()
      summary_box(sprintf("Starting solution: transportation cost %s; plan cost incl. hiring, firing and holding of the ending inventory: %s%s.",
                          fmt_money(ap_transport_cost(t, nw()$X)), fmt_money(pl$total),
                          if (pl$fractional) sprintf(" (workers rounded up: %s)", fmt_money(pl$total_rounded)) else ""))
    })
    output$lc_text <- renderUI({
      pl <- lc()$plan; t <- feasible()
      summary_box(sprintf("Optimal (cheapest cell first) transportation cost: %s; plan cost incl. hiring, firing and holding of the ending inventory: %s%s.",
                          fmt_money(ap_transport_cost(t, lc()$X)), fmt_money(pl$total),
                          if (pl$fractional) sprintf(" (workers rounded up: %s)", fmt_money(pl$total_rounded)) else ""))
    })
    output$cost_tab <- DT::renderDT({
      t <- tp(); d <- ap_data()
      Cs <- ifelse(t$C >= t$M, "M", fmt(t$C, 2))
      df <- data.frame(Source = t$src$name, Cs, check.names = FALSE); names(df)[-1] <- d$periods
      DT::datatable(df, rownames = FALSE, selection = "none", class = "compact cell-border",
                    options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE))
    })
  })
}
