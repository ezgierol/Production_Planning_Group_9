# =============================================================================
# Topic: Pairwise exchange (CRAFT idea)
# Chapter 10 Facility Layout (Example 10.4) - Assignment 4
# Menu: Facility Layout > Pairwise exchange (CRAFT)
#
# Cost = sum flow_ij x rectilinear distance between centroids
# Swap the centroids of every pair, apply the best exchange, repeat until no saving
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

# CRAFT-type pairwise exchange (swap centroids)
layout_dist <- function(x, y, metric = "rectilinear") {
  dx <- abs(outer(x, x, "-")); dy <- abs(outer(y, y, "-"))
  if (metric == "euclidean") sqrt(dx^2 + dy^2) else dx + dy
}

layout_cost <- function(Fm, x, y, metric = "rectilinear", u = 1) sum(Fm * layout_dist(x, y, metric) * u)

craft_exchange <- function(Fm, x, y, names, metric = "rectilinear", u = 1,
                           allowed = NULL, max_iter = 50) {
  n <- length(x); iters <- list(); cur <- layout_cost(Fm, x, y, metric, u)
  start_cost <- cur
  for (it in 1:max_iter) {
    pairs <- t(combn(n, 2))
    res <- data.frame(Exchange = paste(names[pairs[, 1]], names[pairs[, 2]], sep = " - "),
                      i = pairs[, 1], j = pairs[, 2], Cost = NA_real_)
    for (k in seq_len(nrow(pairs))) {
      i <- pairs[k, 1]; j <- pairs[k, 2]
      if (!is.null(allowed) && !allowed[i, j]) next
      xs <- x; ys <- y
      xs[c(i, j)] <- x[c(j, i)]; ys[c(i, j)] <- y[c(j, i)]
      res$Cost[k] <- layout_cost(Fm, xs, ys, metric, u)
    }
    res$Change <- res$Cost - cur
    best <- which.min(res$Cost)
    improve <- length(best) > 0 && res$Cost[best] < cur - 1e-9
    iters[[it]] <- list(table = res, cost_before = cur,
                        chosen = if (improve) res$Exchange[best] else NA,
                        x = x, y = y)
    if (!improve) break
    i <- res$i[best]; j <- res$j[best]
    tmpx <- x[i]; x[i] <- x[j]; x[j] <- tmpx
    tmpy <- y[i]; y[i] <- y[j]; y[j] <- tmpy
    cur <- res$Cost[best]
  }
  list(iterations = iters, x = x, y = y, cost = cur, start_cost = start_cost)
}

fl_craft_cols <- c("Department", "x", "y", "Area")


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

pairwise_exchange_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      radioButtons(ns("metric"), "Distance", c("Rectilinear" = "rectilinear", "Euclidean" = "euclidean"),
                   inline = TRUE),
      numericInput(ns("u"), "Cost per load per unit distance", NA, min = 0),
      textInput(ns("not_allowed"), "Exchanges not allowed (e.g. B-C, A-D)", ""),
      checkboxInput(ns("equal_area"), "Only allow pairs with equal areas or listed as adjacent below", FALSE),
      conditionalPanel(sprintf("input['%s']", ns("equal_area")),
        textInput(ns("adjacent"), "Adjacent pairs", "", placeholder = "e.g. A-B, A-C")),
      helpText("Every allowed pair is evaluated by swapping the two centroids; the best exchange is applied until no exchange lowers the cost.")
    ),
    mainPanel(width = 9,
      page_header("Pairwise exchange (CRAFT idea)", "Total cost = sum of flow x distance between department centroids."),
      fluidRow(column(5, h5("Departments and centroids"), edit_table_ui(ns("depts"), note = "Area is optional (only used by the equal-area option).")),
               column(7, h5("Flow matrix (loads per period)"), edit_table_ui(ns("flow"), cols = TRUE))),
      uiOutput(ns("summary")),
      fluidRow(column(6, plotOutput(ns("before"), height = "300px")),
               column(6, plotOutput(ns("after"), height = "300px"))),
      h4("Iterations"),
      uiOutput(ns("iters"))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

pairwise_exchange_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    depts <- edit_table_server("depts", empty_table(fl_craft_cols))
    flow <- edit_table_server("flow", fl_empty_matrix(), col_prefix = "To")
    parse_pairs <- function(txt, nm) {
      p <- trimws(strsplit(txt, ",")[[1]]); p <- p[p != ""]
      lapply(strsplit(p, "-"), function(z) match(trimws(z), nm))
    }
    calc <- reactive({
      validate_inputs(list(`Cost per load per unit distance` = input$u))
      dp <- depts()
      validate(need(ncol(dp) >= 3, "The department table needs the columns Department, x, y."))
      validate_table(dp, names(dp)[1:3])
      Fm <- table_to_matrix(flow())
      nm <- as.character(dp[[1]]); x <- parse_num(dp[[2]]); y <- parse_num(dp[[3]])
      area <- if (ncol(dp) >= 4) parse_num(dp[[4]]) else rep(NA, length(nm))
      validate(need(nrow(Fm) == length(nm) && ncol(Fm) == length(nm),
                    "The flow matrix must have one row and one column per department."),
               need(all(!is.na(x)) && all(!is.na(y)), "Enter x and y for every department."))
      allowed <- matrix(TRUE, length(nm), length(nm))
      if (isTRUE(input$equal_area)) {
        allowed[] <- FALSE
        eq <- outer(area, area, "==") & !is.na(outer(area, area, "=="))
        allowed[eq] <- TRUE
        for (pr in parse_pairs(input$adjacent, nm)) if (!anyNA(pr)) allowed[pr[1], pr[2]] <- allowed[pr[2], pr[1]] <- TRUE
      }
      for (pr in parse_pairs(input$not_allowed, nm)) if (!anyNA(pr)) allowed[pr[1], pr[2]] <- allowed[pr[2], pr[1]] <- FALSE
      list(res = craft_exchange(Fm, x, y, nm, input$metric, input$u, allowed),
           Fm = Fm, nm = nm, x = x, y = y)
    })
    output$summary <- renderUI({
      r <- calc()$res
      chosen <- na.omit(sapply(r$iterations, `[[`, "chosen"))
      summary_box(sprintf("Start cost = %s; final cost = %s (%s%% lower). Exchanges made: %s.",
                          fmt(r$start_cost), fmt(r$cost), fmt(100 * (1 - r$cost / r$start_cost), 1),
                          if (length(chosen)) paste(chosen, collapse = " then ") else "none"))
    })
    draw <- function(x, y, nm, Fm, main) {
      op <- par(mar = c(4, 4, 2.5, 1)); on.exit(par(op))
      plot(x, y, pch = 15, cex = 3, col = pp_col["navy"], xlim = range(x) + c(-10, 10),
           ylim = range(y) + c(-10, 10), xlab = "x", ylab = "y", main = main, las = 1, asp = 1)
      fl <- Fm + t(Fm); mx <- max(fl)
      for (i in seq_along(x)) for (j in seq_along(x)) if (i < j && fl[i, j] > 0)
        segments(x[i], y[i], x[j], y[j], lwd = 1 + 6 * fl[i, j] / mx, col = adjustcolor(pp_col["orange"], 0.6))
      points(x, y, pch = 15, cex = 3.2, col = pp_col["navy"])
      text(x, y, nm, col = "white", font = 2)
    }
    output$before <- renderPlot({ r <- calc(); draw(r$x, r$y, r$nm, r$Fm,
                                 sprintf("Initial layout (cost %s)", fmt(r$res$start_cost, 1))) })
    output$after <- renderPlot({ r <- calc(); draw(r$res$x, r$res$y, r$nm, r$Fm,
                                sprintf("Final layout (cost %s)", fmt(r$res$cost, 1))) })
    output$iters <- renderUI({
      r <- calc(); its <- r$res$iterations
      lapply(seq_along(its), function(k) {
        it <- its[[k]]; tb <- it$table
        tb$Allowed <- ifelse(is.na(tb$Cost), "no", "yes")
        tb <- tb[, c("Exchange", "Allowed", "Cost", "Change")]
        tagList(
          h5(sprintf("Iteration %d - current cost %s -> %s", k, fmt(it$cost_before),
                     if (is.na(it$chosen)) "no exchange lowers the cost: stop" else paste("best exchange:", it$chosen))),
          renderTable(tb, digits = 1, na = "-", striped = TRUE, bordered = TRUE),
          if (k == 1) tagList(h6("Flow x distance of the initial layout"),
                              renderTable({
                                Dm <- layout_dist(r$x, r$y, input$metric); M <- r$Fm * Dm * input$u
                                data.frame(` ` = r$nm, M, Total = rowSums(M), check.names = FALSE) |>
                                  setNames(c("From \\ To", r$nm, "Total"))
                              }, digits = 1))
        )
      })
    })
  })
}
