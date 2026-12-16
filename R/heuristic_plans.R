# =============================================================================
# Topic: Heuristic plans: chase (zero inventory), level (constant workforce), mixed
# Nahmias, Chapter 3 - Assignment 3
# Menu: Aggregate Planning > Heuristic plans
#
# Chase: W_t = ceiling(net D_t / K n_t)
# Level: W = max_t ceiling(cum. net demand_t / cum. K n_t)
# Mixed: constant workforce between the periods chosen by the user
#
# Needs: helpers.R, aggregate_data.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

# whole = TRUE: round workers up; use_leftover = TRUE: next period's workforce
# takes the leftover stock (from rounding) into account (Nahmias "improved" chase)
ap_chase <- function(d, whole = TRUE, use_leftover = TRUE, rp = TRUE) {
  T <- length(d$D); nd <- ap_net_demand(d)
  W <- P <- numeric(T); Iprev <- d$I0
  for (t in 1:T) {
    need <- if (use_leftover) d$D[t] + (t == T) * d$IT - Iprev else nd[t]
    w <- max(0, need) / d$Kn[t]
    W[t] <- if (whole) ceiling(w - 1e-9) else w
    P[t] <- if (whole) round_prod(W[t] * d$Kn[t], rp) else max(0, need)
    if (whole && P[t] < need) P[t] <- ceiling(W[t] * d$Kn[t])
    Iprev <- Iprev + P[t] - d$D[t]
  }
  ap_build_plan(d, W, P, name = if (whole) "Chase - whole workers" else "Chase - fractional workers")
}

ap_level <- function(d, whole = TRUE, rp = TRUE) {
  nd <- ap_net_demand(d)
  ratio <- cumsum(nd) / cumsum(d$Kn)
  w <- max(0, ratio)
  W <- rep(if (whole) ceiling(w - 1e-9) else w, length(nd))
  P <- if (whole) round_prod(W * d$Kn, rp) else W * d$Kn
  res <- ap_build_plan(d, W, P, name = if (whole) "Level - whole workers" else "Level - fractional workers")
  res$ratio <- ratio
  res
}

# change_at = indices of periods where a new (constant) workforce starts (1 is added)
ap_mixed <- function(d, change_at, whole = TRUE, rp = TRUE) {
  T <- length(d$D)
  starts <- sort(unique(c(1, change_at[change_at >= 1 & change_at <= T])))
  ends <- c(starts[-1] - 1, T)
  W <- P <- numeric(T); Iprev <- d$I0
  for (s in seq_along(starts)) {
    idx <- starts[s]:ends[s]
    need <- cumsum(d$D[idx]) + ifelse(idx == T, d$IT, 0) - Iprev
    w <- max(0, need / cumsum(d$Kn[idx]))
    w <- if (whole) ceiling(w - 1e-9) else w
    W[idx] <- w
    P[idx] <- if (whole) round_prod(w * d$Kn[idx], rp) else w * d$Kn[idx]
    Iprev <- Iprev + sum(P[idx] - d$D[idx])
  }
  ap_build_plan(d, W, P, name = if (whole) "Mixed - whole workers" else "Mixed - fractional workers")
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

ap_plan_view_ui <- function(ns, p) {
  tagList(
    uiOutput(ns(paste0(p, "_summary"))),
    fluidRow(
      column(5, h5("Cost of each item ($)"), tableOutput(ns(paste0(p, "_costs")))),
      column(7, plotOutput(ns(paste0(p, "_cum")), height = "300px"))
    ),
    radioButtons(ns(paste0(p, "_show")), "Plan to show",
                 c("Workers rounded up (whole workers)" = "whole",
                   "Fractional workers" = "frac"), inline = TRUE),
    DT::DTOutput(ns(paste0(p, "_table"))),
    plotOutput(ns(paste0(p, "_wplot")), height = "260px")
  )
}

ap_plan_columns <- c("Period", "Demand", "Days", "K n_t", "Workers", "Hired", "Fired",
                     "Production", "Inventory", "Cum. production", "Cum. demand")

ap_plan_view_server <- function(output, input, p, plans, extra_text = function() NULL) {
  output[[paste0(p, "_summary")]] <- renderUI({
    pl <- plans()
    txt <- sprintf("Fractional plan: %s | Whole workers: %s (rounding adds %s).",
                   fmt_money(pl$frac$total), fmt_money(pl$whole$total),
                   fmt_money(pl$whole$total - pl$frac$total))
    if (pl$whole$shortage) txt <- paste(txt, "WARNING: the rounded plan has a shortage.")
    tagList(summary_box(txt), extra_text())
  })
  output[[paste0(p, "_costs")]] <- renderTable({
    pl <- plans(); ct <- ap_cost_table(pl$frac, pl$whole)
    names(ct)[2:3] <- c("Fractional", "Whole workers")
    ct[, 2:3] <- lapply(ct[, 2:3], fmt, d = 2); ct
  }, striped = TRUE, bordered = TRUE)
  sel <- reactive({ pl <- plans(); if (input[[paste0(p, "_show")]] == "frac") pl$frac else pl$whole })
  output[[paste0(p, "_table")]] <- DT::renderDT({
    pl <- sel(); df <- pl$plan[, ap_plan_columns]
    tot <- df[1, ]; tot[] <- NA; tot$Period <- "Total"
    for (k in c("Demand", "Hired", "Fired", "Production", "Inventory")) tot[[k]] <- sum(df[[k]])
    dt_show(rbind(df, tot), digits = if (input[[paste0(p, "_show")]] == "frac") 2 else 0,
            highlight_last = TRUE)
  })
  output[[paste0(p, "_cum")]] <- renderPlot({
    pl <- sel(); plot_cumulative(pl$plan$Period, pl$plan$`Cum. production`, pl$plan$`Cum. demand`,
                                 main = "Cumulative production vs. cumulative demand")
  })
  output[[paste0(p, "_wplot")]] <- renderPlot({
    pl <- sel()
    op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
    b <- barplot(pl$W, names.arg = pl$plan$Period, col = pp_col["navy"], border = NA, las = 1,
                 ylim = c(0, max(pl$W) * 1.15), ylab = "Workers", main = "Workforce W_t")
    text(b, pl$W, fmt(pl$W, if (input[[paste0(p, "_show")]] == "frac") 1 else 0), pos = 3, cex = 0.85)
  })
}

heuristic_plans_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      uiOutput(ns("data_info")),
      checkboxInput(ns("rp"), "Round production to whole units", TRUE),
      h5("Chase plan"),
      checkboxInput(ns("leftover"), "Use leftover stock from rounding in the next period", FALSE),
      h5("Mixed plan"),
      uiOutput(ns("change_ui")),
      helpText("The workforce is constant between two change periods; each level is the smallest one that avoids shortages.")
    ),
    mainPanel(width = 9,
      page_header("Heuristic plans", "Zero-inventory (chase), constant workforce (level) and mixed plans."),
      tabsetPanel(
        tabPanel("Zero inventory (chase)", ap_plan_view_ui(ns, "chase")),
        tabPanel("Constant workforce (level)", ap_plan_view_ui(ns, "level"),
                 h5("Workforce needed to cover cumulative net demand"), tableOutput(ns("ratio"))),
        tabPanel("Mixed plan", ap_plan_view_ui(ns, "mixed")),
        tabPanel("Compare plans", tableOutput(ns("compare")), plotOutput(ns("cmp_plot"), height = "320px")),
        tabPanel("Method", formula_box(
          p("Chase: $$W_t = \\left\\lceil \\frac{\\text{net } D_t}{K n_t} \\right\\rceil$$ hire or fire every period, (almost) no inventory."),
          p("Level: $$W = \\max_t \\left\\lceil \\frac{\\sum_{i\\le t} \\text{net } D_i}{\\sum_{i \\le t} K n_i} \\right\\rceil$$ hire or fire only at the start."),
          p("Mixed: cover the cumulative net demand curve with a few straight lines; the workforce changes only in the chosen periods."),
          p("Cost = $$c_H \\sum H_t + c_F \\sum F_t + c_I \\sum I_t$$ (plus c_R for regular production when it is not zero).")))
      )
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

heuristic_plans_server <- function(id, ap_data, ap_store) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    output$data_info <- renderUI({
      d <- ap_data()
      helpText(icon("table"), sprintf(" %d periods, K = %s. Edit the data under Aggregate Planning > Data.",
                                      length(d$D), fmt(d$K, 5)))
    })
    output$change_ui <- renderUI({
      d <- ap_data(); T <- length(d$D)
      ch <- setNames(as.character(2:T), d$periods[2:T])
      selectizeInput(ns("change"), "Periods in which the workforce changes", ch,
                     selected = if (T >= 5) "5" else NULL, multiple = TRUE)
    })

    chase <- reactive({ d <- ap_data()
      list(frac = ap_chase(d, FALSE), whole = ap_chase(d, TRUE, isTRUE(input$leftover), input$rp)) })
    level <- reactive({ d <- ap_data()
      list(frac = ap_level(d, FALSE), whole = ap_level(d, TRUE, input$rp)) })
    mixed <- reactive({ d <- ap_data(); ch <- as.integer(input$change %||% integer(0))
      list(frac = ap_mixed(d, ch, FALSE), whole = ap_mixed(d, ch, TRUE, input$rp)) })

    observe({ ap_store$chase <- chase()$whole; ap_store$level <- level()$whole; ap_store$mixed <- mixed()$whole })

    ap_plan_view_server(output, input, "chase", chase)
    ap_plan_view_server(output, input, "level", level)
    ap_plan_view_server(output, input, "mixed", mixed, function() {
      d <- ap_data(); ch <- sort(as.integer(input$change %||% integer(0)))
      helpText(sprintf("Workforce changes at the start of: %s",
                       paste(d$periods[c(1, ch)], collapse = ", ")))
    })

    output$ratio <- renderTable({
      d <- ap_data(); nd <- ap_net_demand(d)
      data.frame(Period = d$periods, `Cum. net demand` = cumsum(nd), `Cum. units per worker` = cumsum(d$Kn),
                 Ratio = cumsum(nd) / cumsum(d$Kn), check.names = FALSE)
    }, digits = 3)

    output$compare <- renderTable({
      ct <- ap_cost_table(chase()$whole, level()$whole, mixed()$whole)
      names(ct)[2:4] <- c("Chase", "Level", "Mixed")
      ct[, 2:4] <- lapply(ct[, 2:4], fmt, d = 2); ct
    }, striped = TRUE, bordered = TRUE)
    output$cmp_plot <- renderPlot({
      d <- ap_data(); pls <- list(Chase = chase()$whole, Level = level()$whole, Mixed = mixed()$whole)
      T <- length(d$D); cd <- pls$Chase$plan$`Cum. demand`
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      yl <- range(0, cd, sapply(pls, function(p) p$plan$`Cum. production`))
      plot(0:T, c(0, cd), type = "b", pch = 19, lwd = 3, col = pp_col["navy"], ylim = yl, xaxt = "n",
           las = 1, xlab = "Period", ylab = "Units", main = "Cumulative production of the three plans")
      axis(1, at = 0:T, labels = c("Start", d$periods))
      cols <- pp_col[c("orange", "teal", "red")]
      for (i in 1:3) lines(0:T, c(0, pls[[i]]$plan$`Cum. production`), type = "b", lty = 2, lwd = 2, col = cols[i])
      legend("topleft", bty = "n", lwd = 2, col = c(pp_col["navy"], cols), lty = c(1, 2, 2, 2),
             legend = c("Cum. demand", names(pls)))
    })
  })
}
