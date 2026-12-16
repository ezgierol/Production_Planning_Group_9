# =============================================================================
# Topic: Transportation method for aggregate planning
# Nahmias, Chapter 3 (Bowman's transportation formulation) - Assignment 3
# Menu: Aggregate Planning > Transportation method
#
# Sources: initial inventory, regular time, overtime, subcontracting of every period
# Cell cost = production cost + c_I (j - i); back orders (j < i) cost M
# North-west corner start and cheapest cell first; checked with lpSolve::lp.transport()
#
# Needs: helpers.R, aggregate_data.R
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
  list(src = src, dem = dem, C = C, excess = excess, M = M, T = T,
       feasible = excess >= -1e-9)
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

# Optimal transportation solution with lpSolve (to check the heuristic)
ap_transport_optimal <- function(tp) {
  Cfull <- cbind(tp$C, 0)
  sol <- lpSolve::lp.transport(Cfull, "min", rep("=", nrow(Cfull)), tp$src$cap,
                               rep("=", ncol(Cfull)), c(tp$dem, max(0, tp$excess)))
  list(X = sol$solution, cost = sol$objval, status = sol$status)
}

ap_transport_cost <- function(tp, X) sum(X[, 1:tp$T] * tp$C)

# Turn an allocation into a production plan
ap_transport_plan <- function(d, tp, X, name) {
  T <- tp$T
  used <- rowSums(X[, 1:T, drop = FALSE])
  by_type <- function(type) sapply(1:T, function(t) sum(used[tp$src$period == t & tp$src$type == type]))
  R <- by_type("Regular"); O <- by_type("Overtime"); S <- by_type("Subcontract")
  P <- R + O
  I <- d$I0 + cumsum(P + S - d$D)
  costs <- c(`Regular time` = d$cR * sum(R), Overtime = (d$cR + d$cO) * sum(O),
             Subcontracting = d$cS * sum(S), Holding = d$cI * sum(pmax(I, 0)))
  plan <- data.frame(Period = d$periods, Demand = d$D, `Regular time` = R, Overtime = O,
                     Subcontract = S, `Total supply` = P + S, Inventory = I,
                     `Cum. production` = d$I0 + cumsum(P + S),
                     `Cum. demand` = cumsum(d$D) + c(rep(0, T - 1), d$IT), check.names = FALSE)
  list(name = name, plan = plan, costs = costs, total = sum(costs), P = P + S, I = I,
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
      h5("Default capacities"),
      radioButtons(ns("wbase"), "Workforce for regular-time capacity",
                   c("Starting workforce W0" = "w0", "Constant (level) workforce" = "level",
                     "Enter a number" = "manual")),
      conditionalPanel(sprintf("input['%s'] == 'manual'", ns("wbase")),
        numericInput(ns("wman"), "Workers", 300, min = 0)),
      numericInput(ns("ot_share"), "Overtime capacity = share of regular capacity", 0.2, min = 0, step = 0.05),
      numericInput(ns("sc_cap"), "Subcontracting capacity per period", 300, min = 0),
      actionButton(ns("fill"), "Fill the capacity table", icon = icon("arrows-rotate"),
                   class = "btn-sm"),
      helpText("Unit costs come from the Data page: regular c_R, overtime c_R + c_O, subcontract c_S, holding c_I per period. Set them there (Densepack has c_R = 0).")
    ),
    mainPanel(width = 9,
      page_header("Transportation method", "Bowman's transportation formulation of the aggregate planning problem."),
      tabsetPanel(
        tabPanel("Capacities", h5("Capacity of each source (units per period)"),
                 edit_table_ui(ns("cap"), rows = FALSE)),
        tabPanel("North-west corner", uiOutput(ns("nw_text")), DT::DTOutput(ns("nw_tab")),
                 fluidRow(column(5, tableOutput(ns("nw_costs"))), column(7, plotOutput(ns("nw_cum"), height = "280px"))),
                 DT::DTOutput(ns("nw_plan"))),
        tabPanel("Optimal (cheapest cell first)", uiOutput(ns("lc_text")), DT::DTOutput(ns("lc_tab")),
                 fluidRow(column(5, tableOutput(ns("lc_costs"))), column(7, plotOutput(ns("lc_cum"), height = "280px"))),
                 DT::DTOutput(ns("lc_plan"))),
        tabPanel("Cost table", helpText("Cost of one unit from each source (row) for each period (column). M = not allowed (back order)."),
                 DT::DTOutput(ns("cost_tab"))),
        tabPanel("Method", formula_box(
          p("Cell cost = production cost of the source + $$c_I \\times (j - i)$$ for holding from period i to period j."),
          p("North-west corner: start in the top-left cell, ship as much as possible, move right when the column is full or down when the row is empty."),
          p("Cheapest cell first: repeatedly fill the cheapest available cell. Because units cannot be back-ordered, the cost table has a special structure and this gives the optimal plan; the app checks it with an LP solver.")))
      )
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

transportation_server <- function(id, ap_data, ap_store) {
  moduleServer(id, function(input, output, session) {
    output$data_info <- renderUI({
      d <- ap_data()
      helpText(icon("table"), sprintf(" %d periods, c_R = %s, c_O = %s, c_S = %s, c_I = %s.",
                                      length(d$D), d$cR, d$cO, d$cS, d$cI))
    })
    default_cap <- reactive({
      input$fill
      d <- ap_data()
      isolate({
        W <- switch(input$wbase %||% "w0", w0 = d$W0, level = ceiling(max(cumsum(ap_net_demand(d)) / cumsum(d$Kn)) - 1e-9),
                    manual = input$wman %||% d$W0)
        reg <- round(W * d$Kn)
        data.frame(Period = d$periods, Regular = reg, Overtime = round(reg * input$ot_share),
                   Subcontract = rep(input$sc_cap, length(reg)))
      })
    })
    cap <- edit_table_server("cap", default_cap)

    tp <- reactive({
      d <- ap_data(); cp <- cap()
      validate(need(nrow(cp) == length(d$D), "The capacity table must have one row per period (press 'Fill the capacity table')."))
      cp$Regular <- parse_num(cp$Regular); cp$Overtime <- parse_num(cp$Overtime)
      cp$Subcontract <- parse_num(cp$Subcontract)
      validate(need(all(!is.na(unlist(cp[, -1]))) && all(unlist(cp[, -1]) >= 0),
                    "Capacities must be non-negative numbers."))
      t <- ap_transport_setup(d, cp, input$use_ot, input$use_sc)
      validate(need(t$feasible, sprintf("Total capacity is %s units short of total demand. Increase the capacities (e.g. choose the level workforce and press 'Fill the capacity table').",
                                        fmt(-t$excess, 0))))
      t
    })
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
    nw <- reactive({ t <- tp(); X <- ap_transport_nw(t); list(X = X, plan = ap_transport_plan(ap_data(), t, X, "North-west corner")) })
    lc <- reactive({ t <- tp(); X <- ap_transport_leastcost(t); list(X = X, plan = ap_transport_plan(ap_data(), t, X, "Cheapest cell first")) })
    opt <- reactive(ap_transport_optimal(tp()))
    observe({ ap_store$transport <- lc()$plan })

    plan_outputs <- function(prefix, res) {
      output[[paste0(prefix, "_tab")]] <- DT::renderDT(show_tableau(tp(), res()$X))
      output[[paste0(prefix, "_costs")]] <- renderTable({
        pl <- res()$plan
        data.frame(`Cost item` = c(names(pl$costs), "TOTAL"), `Cost ($)` = fmt(c(pl$costs, pl$total)),
                   check.names = FALSE)
      }, striped = TRUE, bordered = TRUE)
      output[[paste0(prefix, "_cum")]] <- renderPlot({
        pl <- res()$plan$plan
        plot_cumulative(pl$Period, pl$`Cum. production`, pl$`Cum. demand`)
      })
      output[[paste0(prefix, "_plan")]] <- DT::renderDT(dt_show(res()$plan$plan[, 1:7], 0))
    }
    plan_outputs("nw", nw); plan_outputs("lc", lc)

    output$nw_text <- renderUI({
      pl <- nw()$plan; t <- tp()
      summary_box(sprintf("Starting solution: transportation cost %s (plan cost incl. holding of the ending inventory: %s).%s",
                          fmt_money(ap_transport_cost(t, nw()$X)), fmt_money(pl$total),
                          if (pl$uses_M) " It uses a back-order (M) cell, so it is not a valid plan - it only starts the method." else ""))
    })
    output$lc_text <- renderUI({
      pl <- lc()$plan; o <- opt(); t <- tp()
      tc <- ap_transport_cost(t, lc()$X)
      same <- abs(tc - o$cost) < 1e-6
      summary_box(sprintf("Cheapest-cell-first transportation cost: %s (plan cost incl. holding of the ending inventory: %s). LP check of the optimum: %s -> %s",
                          fmt_money(tc), fmt_money(pl$total), fmt_money(o$cost),
                          if (same) "the solution is optimal." else "the LP finds a cheaper allocation; use the LP solution."))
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
