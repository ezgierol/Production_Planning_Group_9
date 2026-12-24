# =============================================================================
# Topic: Locational break-even analysis
# Chapter 10 Facility Location (AC Delco example) - Assignment 4
# Menu: Facility Location > Break-even analysis
#
# TC_j(Q) = F_j + v_j Q;  crossover volume Q = (F_j - F_i) / (v_i - v_j)
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

# lower envelope of total cost lines F_j + v_j Q for Q >= 0
breakeven_ranges <- function(Fc, v, names, Qmax) {
  bp <- c(0)
  for (i in seq_along(Fc)) for (j in seq_along(Fc)) if (i < j && v[i] != v[j]) {
    q <- (Fc[j] - Fc[i]) / (v[i] - v[j]); if (q > 0 && q < Qmax) bp <- c(bp, q)
  }
  bp <- sort(unique(c(bp, Qmax)))
  segs <- data.frame(from = bp[-length(bp)], to = bp[-1])
  segs$best <- sapply(seq_len(nrow(segs)), function(k) {
    q <- (segs$from[k] + segs$to[k]) / 2; names[which.min(Fc + v * q)]
  })
  # merge consecutive ranges with the same best site
  out <- segs[1, ]
  for (k in seq_len(nrow(segs))[-1]) {
    if (segs$best[k] == out$best[nrow(out)]) out$to[nrow(out)] <- segs$to[k] else out <- rbind(out, segs[k, ])
  }
  out
}

loc_be_cols <- c("Site", "Fixed cost", "Variable cost")


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

break_even_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      numericInput(ns("Q"), "Expected volume Q", NA, min = 0),
      numericInput(ns("price"), "Selling price per unit (optional)", NA, min = 0),
      numericInput(ns("Qmax"), "Largest volume on the chart (optional)", NA, min = 1)
    ),
    mainPanel(width = 9,
      page_header("Locational break-even analysis", "Total cost of site j: TC_j(Q) = F_j + v_j Q."),
      edit_table_ui(ns("tbl")),
      uiOutput(ns("summary")),
      fluidRow(column(7, plotOutput(ns("plot"), height = "360px")),
               column(5, h5("Cheapest site by volume range"), tableOutput(ns("ranges")),
                      h5(textOutput(ns("tc_title"))), tableOutput(ns("tc")))),
      h5("Crossover volumes (all pairs)"), tableOutput(ns("cross"))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

break_even_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    tbl <- edit_table_server("tbl", empty_table(loc_be_cols))
    calc <- reactive({
      df <- tbl()
      validate(need(ncol(df) >= 3, "The table needs the columns Site, Fixed cost, Variable cost."))
      validate_table(df, names(df)[2:3])
      nm <- as.character(df[[1]]); Fc <- parse_num(df[[2]]); v <- parse_num(df[[3]])
      validate(need(all(Fc >= 0) && all(v >= 0), "Fixed and variable costs cannot be negative."))
      validate_inputs(list(`Expected volume Q` = input$Q))
      # chart range: the user's value, or twice the largest crossover / the volume Q
      cross <- unlist(lapply(seq_along(Fc), function(i) lapply(seq_along(Fc), function(j)
        if (i < j && v[i] != v[j]) (Fc[j] - Fc[i]) / (v[i] - v[j]) else NULL)))
      cross <- cross[cross > 0]
      Qm <- if (isTRUE(input$Qmax > 0)) max(input$Qmax, input$Q) else max(1, 2 * input$Q, 1.5 * cross)
      list(nm = nm, Fc = Fc, v = v, Qm = Qm, ranges = breakeven_ranges(Fc, v, nm, Qm))
    })
    output$summary <- renderUI({
      r <- calc(); tc <- r$Fc + r$v * input$Q; b <- which.min(tc)
      txt <- sprintf("At Q = %s the cheapest site is %s with total cost %s.", fmt(input$Q, 0), r$nm[b], fmt_money(tc[b], 0))
      if (isTRUE(input$price > 0)) txt <- paste(txt, sprintf("Profit = %s x %s - %s = %s.", fmt(input$price, 2),
                                                          fmt(input$Q, 0), fmt(tc[b], 0), fmt_money(input$price * input$Q - tc[b], 0)))
      summary_box(txt)
    })
    output$tc_title <- renderText(sprintf("Total cost at Q = %s", fmt(input$Q, 0)))
    output$tc <- renderTable({
      r <- calc(); tc <- r$Fc + r$v * input$Q
      data.frame(Site = r$nm, `F + vQ` = sprintf("%s + %s", fmt(r$Fc, 0), fmt(r$v * input$Q, 0)),
                 `Total cost` = fmt(tc, 0), check.names = FALSE)
    })
    output$ranges <- renderTable({
      rg <- calc()$ranges
      data.frame(`Volume from` = fmt(rg$from, 1), `to` = fmt(rg$to, 1), `Best site` = rg$best, check.names = FALSE)
    })
    output$cross <- renderTable({
      r <- calc(); out <- data.frame()
      for (i in seq_along(r$nm)) for (j in seq_along(r$nm)) if (i < j) {
        q <- if (r$v[i] != r$v[j]) (r$Fc[j] - r$Fc[i]) / (r$v[i] - r$v[j]) else NA
        out <- rbind(out, data.frame(Pair = paste(r$nm[i], "-", r$nm[j]),
                                     `Crossover volume` = ifelse(is.na(q) || q < 0, "none (lines do not cross for Q > 0)", fmt(q, 2)),
                                     check.names = FALSE))
      }
      out
    })
    output$plot <- renderPlot({
      r <- calc(); Qm <- r$Qm
      q <- seq(0, Qm, length.out = 200)
      cols <- unname(pp_col[c("navy", "orange", "teal", "red", "purple", "gold", "green", "grey")])
      op <- par(mar = c(4, 5.5, 2.5, 1)); on.exit(par(op))
      ymax <- max(r$Fc + r$v * Qm)
      plot(NA, xlim = c(0, Qm), ylim = c(0, ymax), las = 1, xlab = "Volume Q", ylab = "",
           main = "Total cost lines")
      mtext("Total cost ($)", 2, line = 4.2)
      grid(col = "grey85")
      for (k in seq_along(r$nm)) abline(a = r$Fc[k], b = r$v[k], col = cols[(k - 1) %% 8 + 1], lwd = 2)
      env <- sapply(q, function(x) min(r$Fc + r$v * x))
      lines(q, env, lwd = 5, col = adjustcolor("black", 0.25))
      for (b in r$ranges$to[-nrow(r$ranges)]) abline(v = b, lty = 3)
      abline(v = input$Q, lty = 2, col = pp_col["red"])
      legend("topleft", bty = "n", lwd = 2, col = cols[seq_along(r$nm)], legend = r$nm)
    })
  })
}
