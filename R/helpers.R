# =============================================================================
# helpers.R - common building blocks used by every topic file
#
# Shiny loads every file in the R/ folder automatically, so the functions
# below can be used in all topic files. Upload this file FIRST: the topic
# files (moving_average.R, linear_programming.R, ...) call these functions.
#
# Packages used in the project: shiny, bslib, DT, readxl, writexl, lpSolve
# =============================================================================


# -----------------------------------------------------------------------------
# General: formatting, file upload, editable tables, plots, page style
# -----------------------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || is.na(a[1])) b else a

pp_col <- c(navy = "#1f4e79", orange = "#e07b39", teal = "#2a9d8f",
            red = "#c0392b", purple = "#7b5ea7", grey = "#7f8c8d",
            gold = "#d4a017", green = "#3c8d40")

fmt <- function(x, d = 2) {
  ifelse(is.na(x), "", formatC(x, format = "f", big.mark = ",", digits = d))
}

fmt_money <- function(x, d = 2) paste0("$", fmt(x, d))

# Handles both comma- and semicolon-separated CSV files (Turkish Excel uses ";").
read_table_file <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (ext == "csv" || ext == "txt") {
    df <- tryCatch(utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE),
                   error = function(e) NULL)
    if (is.null(df) || ncol(df) == 1) {
      df <- utils::read.csv2(path, check.names = FALSE, stringsAsFactors = FALSE)
    }
  } else if (ext %in% c("xlsx", "xls")) {
    df <- as.data.frame(readxl::read_excel(path))
  } else {
    stop("Please upload a .csv, .xlsx or .xls file.")
  }
  # drop completely empty rows and columns
  df <- df[rowSums(!is.na(df) & df != "") > 0, , drop = FALSE]
  df <- df[, colSums(!is.na(df)) > 0, drop = FALSE]
  rownames(df) <- NULL
  df
}

parse_num <- function(x, M = 1e6) {
  x <- trimws(as.character(x))
  x <- gsub(",", ".", x, fixed = TRUE)
  out <- suppressWarnings(as.numeric(x))
  out[toupper(x) %in% c("M", "BIGM", "INF")] <- M
  out
}

dt_show <- function(df, digits = 2, highlight_last = FALSE, pageLength = NULL) {
  num_cols <- which(vapply(df, is.numeric, logical(1)))
  opts <- list(dom = if (is.null(pageLength)) "t" else "tp",
               paging = !is.null(pageLength), ordering = FALSE, scrollX = TRUE)
  if (!is.null(pageLength)) opts$pageLength <- pageLength
  tb <- DT::datatable(df, rownames = FALSE, selection = "none",
                      class = "compact stripe hover", options = opts)
  if (length(num_cols) > 0) {
    whole <- num_cols[vapply(df[num_cols], function(x) all(is.na(x) | abs(x - round(x)) < 1e-9), logical(1))]
    frac <- setdiff(num_cols, whole)
    if (length(frac) > 0) tb <- DT::formatRound(tb, frac, digits = digits)
    if (length(whole) > 0) tb <- DT::formatRound(tb, whole, digits = 0)
  }
  if (highlight_last) {
    tb <- DT::formatStyle(tb, 1, target = "row",
                          fontWeight = DT::styleEqual(df[nrow(df), 1], "bold"))
  }
  tb
}

# Returns a reactive data frame. Cells are edited with a double click.
edit_table_ui <- function(id, upload = TRUE, rows = TRUE, cols = FALSE,
                          note = "Double-click a cell, type the new value, then click outside the cell (or press Tab).") {
  ns <- NS(id)
  tagList(
    DT::DTOutput(ns("tbl")),
    div(class = "edit-tools",
        if (rows) actionButton(ns("add_row"), "Add row", icon = icon("plus"), class = "btn-sm"),
        if (rows) actionButton(ns("del_row"), "Delete last row", icon = icon("minus"), class = "btn-sm"),
        if (cols) actionButton(ns("add_col"), "Add column", icon = icon("plus"), class = "btn-sm"),
        if (cols) actionButton(ns("del_col"), "Delete last column", icon = icon("minus"), class = "btn-sm"),
        actionButton(ns("reset"), "Reset example", icon = icon("rotate-left"), class = "btn-sm")
    ),
    if (upload) div(class = "edit-upload",
                    fileInput(ns("file"), NULL, accept = c(".csv", ".xlsx", ".xls"),
                              buttonLabel = "Upload CSV/Excel", placeholder = "optional")),
    if (!is.null(note)) helpText(note)
  )
}

edit_table_server <- function(id, init, col_prefix = "Col") {
  moduleServer(id, function(input, output, session) {
    get_init <- function() if (is.reactive(init)) init() else init
    rv <- reactiveVal(isolate(get_init()))
    if (is.reactive(init)) observeEvent(init(), rv(init()), ignoreInit = TRUE)

    output$tbl <- DT::renderDT({
      DT::datatable(rv(), rownames = FALSE, selection = "none",
                    editable = list(target = "cell"),
                    class = "compact cell-border",
                    options = list(dom = "t", paging = FALSE, ordering = FALSE,
                                   scrollX = TRUE))
    })
    observeEvent(input$tbl_cell_edit, {
      df <- rv()
      info <- input$tbl_cell_edit
      j <- info$col + 1
      val <- info$value
      if (is.numeric(df[[j]])) val <- parse_num(val)
      df[info$row, j] <- val
      rv(df)
    })
    observeEvent(input$add_row, {
      df <- rv()
      new <- df[nrow(df), , drop = FALSE]
      for (j in seq_along(new)) {
        if (is.numeric(new[[j]])) new[[j]] <- 0 else new[[j]] <- paste0("New ", nrow(df) + 1)
      }
      rv(rbind(df, new))
    })
    observeEvent(input$del_row, {
      df <- rv()
      if (nrow(df) > 1) rv(df[-nrow(df), , drop = FALSE])
    })
    observeEvent(input$add_col, {
      df <- rv()
      nm <- paste(col_prefix, ncol(df))
      df[[nm]] <- if (is.numeric(df[[ncol(df)]])) 0 else "0"
      rv(df)
    })
    observeEvent(input$del_col, {
      df <- rv()
      if (ncol(df) > 2) rv(df[, -ncol(df), drop = FALSE])
    })
    observeEvent(input$reset, rv(get_init()))
    observeEvent(input$file, {
      df <- tryCatch(read_table_file(input$file$datapath, input$file$name),
                     error = function(e) {
                       showNotification(conditionMessage(e), type = "error"); NULL
                     })
      if (!is.null(df)) rv(df)
    })
    rv
  })
}

table_to_matrix <- function(df, M = 1e6) {
  m <- as.matrix(as.data.frame(lapply(df[, -1, drop = FALSE], parse_num, M = M)))
  rownames(m) <- as.character(df[[1]])
  colnames(m) <- names(df)[-1]
  m[is.na(m)] <- 0
  m
}

plot_cumulative <- function(periods, cum_supply, cum_demand,
                            main = "Cumulative production vs. cumulative net demand",
                            supply_lab = "Cumulative production") {
  T <- length(periods)
  x <- 0:T
  ys <- c(0, cum_supply); yd <- c(0, cum_demand)
  op <- par(mar = c(4, 4.5, 3, 1)); on.exit(par(op))
  plot(x, yd, type = "n", ylim = range(0, ys, yd), xaxt = "n",
       xlab = "Period", ylab = "Units", main = main, las = 1)
  axis(1, at = x, labels = c("Start", periods))
  grid(nx = NA, ny = NULL, col = "grey85")
  polygon(c(x, rev(x)), c(ys, rev(yd)), col = adjustcolor(pp_col["teal"], 0.12), border = NA)
  lines(x, yd, type = "b", pch = 19, lwd = 2, col = pp_col["navy"])
  lines(x, ys, type = "b", pch = 17, lwd = 2, col = pp_col["orange"], lty = 2)
  legend("topleft", bty = "n", lwd = 2, pch = c(19, 17), lty = c(1, 2),
         col = pp_col[c("navy", "orange")],
         legend = c("Cumulative net demand", supply_lab))
}

page_header <- function(title, subtitle = NULL) {
  div(class = "page-header",
      h3(title),
      if (!is.null(subtitle)) p(class = "text-muted", subtitle))
}

summary_box <- function(text) div(class = "summary-box", icon("lightbulb"), " ", text)

formula_box <- function(...) withMathJax(div(class = "formula-box", ...))

# safe numeric input check: TRUE if all values given and non-negative
ok_nonneg <- function(...) {
  v <- c(...)
  length(v) > 0 && all(!is.na(v)) && all(v >= 0)
}

app_css <- "
body { background: #f6f8fb; }
.navbar { box-shadow: 0 2px 6px rgba(0,0,0,.08); }
.navbar-brand { font-weight: 700; letter-spacing: .3px; }
.dropdown-menu { font-size: .95rem; }
.page-header h3 { margin-top: 6px; margin-bottom: 2px; color: #1f4e79; font-weight: 600; }
.page-header p { margin-bottom: 14px; }
.well { background: #ffffff; border: 1px solid #e3e8ef; box-shadow: none; }
.summary-box { background: #eef5fb; border-left: 4px solid #1f4e79; padding: 9px 13px;
               margin: 8px 0 12px 0; border-radius: 4px; }
.formula-box { background: #fffdf5; border: 1px solid #f0e2b6; border-radius: 4px; padding: 8px 14px;
               margin-top: 12px; overflow-x: auto; }
.edit-tools .btn { margin: 4px 4px 4px 0; }
.edit-upload .form-group { margin-bottom: 4px; }
.dl-buttons .btn { margin: 8px 6px 8px 0; }
table.mat { width: auto; margin-bottom: 14px; }
table.mat td, table.mat th { text-align: center; padding: 3px 9px; min-width: 46px; }
.home-card { background: #fff; border: 1px solid #e3e8ef; border-radius: 6px; padding: 14px 16px;
             margin-bottom: 16px; min-height: 190px; }
.home-card h4 { color: #1f4e79; font-weight: 600; margin-top: 0; }
.home-card ul { padding-left: 18px; margin-bottom: 0; }
pre { background: #f4f6f9; }
"


# -----------------------------------------------------------------------------
# Forecasting and Time Series: error measures and the common result screen
# -----------------------------------------------------------------------------

error_metrics <- function(F, D) {
  ok <- !is.na(F) & !is.na(D)
  e <- F[ok] - D[ok]
  if (length(e) == 0) {
    return(data.frame(Measure = c("MAD", "MSE", "MAPE (%)", "Bias (mean error)", "n"),
                      Value = NA))
  }
  data.frame(
    Measure = c("MAD", "MSE", "MAPE (%)", "Bias (mean error)", "n"),
    Value = c(mean(abs(e)), mean(e^2), mean(abs(e / D[ok])) * 100, mean(e), length(e))
  )
}

metric_value <- function(F, D, crit = "MSE") {
  m <- error_metrics(F, D)
  switch(crit,
         MAD = m$Value[1], MSE = m$Value[2], MAPE = m$Value[3], m$Value[2])
}

fc_regression_line <- function(D, k = length(D)) {
  k <- max(2, min(k, length(D)))
  y <- D[1:k]; t <- 1:k; n <- k
  Sxy <- n * sum(t * y) - (n * (n + 1) / 2) * sum(y)
  Sxx <- n^2 * (n + 1) * (2 * n + 1) / 6 - n^2 * (n + 1)^2 / 4
  b <- Sxy / Sxx
  a <- mean(y) - b * (n + 1) / 2
  list(a = a, b = b)   # a = level at t = 0, b = slope per period
}

# fun(params) must return a fitted vector; grid is a data.frame of parameter values
fc_grid_search <- function(fun, grid, D, crit = "MSE", from = 1) {
  sel <- seq_along(D) >= from
  vals <- apply(grid, 1, function(p) {
    f <- tryCatch(fun(as.list(p)), error = function(e) rep(NA, length(D)))
    v <- metric_value(f[sel], D[sel], crit)
    if (is.na(v)) Inf else v
  })
  best <- which.min(vals)
  list(best = as.list(grid[best, , drop = FALSE]), value = vals[best],
       all = cbind(grid, value = vals))
}

# Run a grid search and show the result
fc_search_text <- function(sr, crit) {
  p <- paste(sprintf("%s = %s", names(sr$best), sapply(sr$best, function(x) fmt(x, 3))),
             collapse = ", ")
  sprintf("Best parameters by %s: %s (%s = %s)", crit, p, crit, fmt(sr$value, 3))
}

fc_param_mode_ui <- function(ns) {
  tagList(
    radioButtons(ns("mode"), "Parameters",
                 c("Enter manually" = "manual", "Search for the best value" = "search"),
                 inline = TRUE),
    conditionalPanel(sprintf("input['%s'] == 'search'", ns("mode")),
      selectInput(ns("crit"), "Minimize", c("MSE", "MAD", "MAPE"), selected = "MSE"))
  )
}

fc_common_inputs_ui <- function(ns, h_default = 4) {
  tagList(
    numericInput(ns("h"), "Periods to forecast ahead", h_default, min = 1, step = 1),
    numericInput(ns("from"), "Compute errors from period", 1, min = 1, step = 1),
    helpText("Errors e_t = F_t - D_t are computed for the periods that have a forecast, starting from this period.")
  )
}

# Initial value inputs (level, and slope for Holt)
fc_init_ui <- function(ns, slope = FALSE) {
  choices <- c("Fit a regression line on the first k periods" = "regression",
               "Enter manually" = "manual")
  if (!slope) choices <- c(choices, "Average of the first k periods" = "average",
                           "First observation (F1 = D1)" = "first")
  tagList(
    h5("Initial values"),
    radioButtons(ns("init"), NULL, choices),
    conditionalPanel(sprintf("input['%s'] == 'regression' || input['%s'] == 'average'",
                             ns("init"), ns("init")),
      numericInput(ns("k"), "k (baseline periods)", 4, min = 2, step = 1)),
    conditionalPanel(sprintf("input['%s'] == 'manual'", ns("init")),
      if (slope) fluidRow(column(6, numericInput(ns("S0"), "Level S0", 200)),
                          column(6, numericInput(ns("G0"), "Slope G0", 10)))
      else numericInput(ns("F1"), "Initial forecast F1", 200))
  )
}

fc_results_ui <- function(ns, extra_tabs = NULL) {
  tagList(
    uiOutput(ns("summary")),
    fluidRow(
      column(8, plotOutput(ns("plot"), height = "360px")),
      column(4, h5("Error measures"), tableOutput(ns("metrics")),
             h5("Forecasts for future periods"), tableOutput(ns("future")))
    ),
    do.call(tabsetPanel, c(list(
      tabPanel("Forecast table", DT::DTOutput(ns("table")))),
      extra_tabs))
  )
}

# res() must return: D, labels, fitted, future, from, title, extra (optional
# data.frame with extra columns for the table), info (optional text)
fc_results_server <- function(output, res, digits = 2) {
  output$summary <- renderUI({
    r <- res(); if (is.null(r$info)) return(NULL)
    summary_box(r$info)
  })
  output$metrics <- renderTable({
    r <- res()
    sel <- seq_along(r$D) >= r$from
    m <- error_metrics(r$fitted[sel], r$D[sel])
    m$Value <- ifelse(m$Measure == "n", as.character(m$Value), fmt(m$Value, 3))
    m
  }, striped = TRUE, bordered = TRUE)
  output$future <- renderTable({
    r <- res(); n <- length(r$D)
    data.frame(Period = n + seq_along(r$future), Forecast = fmt(r$future, digits))
  }, striped = TRUE, bordered = TRUE)
  output$plot <- renderPlot({
    r <- res(); n <- length(r$D); h <- length(r$future)
    op <- par(mar = c(4, 4.5, 3, 1)); on.exit(par(op))
    yr <- range(c(r$D, r$fitted, r$future), na.rm = TRUE)
    plot(1:n, r$D, type = "n", xlim = c(1, n + h), ylim = yr, las = 1,
         xlab = "Period t", ylab = "Demand / forecast", main = r$title)
    rect(n + 0.5, yr[1] - diff(yr), n + h + 1, yr[2] + diff(yr),
         col = "grey95", border = NA)
    grid(col = "grey85")
    lines(1:n, r$D, type = "b", pch = 19, lwd = 2, col = pp_col["navy"])
    lines(1:n, r$fitted, type = "b", pch = 1, lwd = 2, lty = 2, col = pp_col["orange"])
    lines(c(n, n + seq_len(h)), c(r$D[n], r$future),
          type = "b", pch = 17, lwd = 2, col = pp_col["red"])
    legend("topleft", bty = "n", lwd = 2, lty = c(1, 2, 1), pch = c(19, 1, 17),
           col = pp_col[c("navy", "orange", "red")],
           legend = c("Demand D_t", "One-step forecast F_t", "Future forecasts"))
  })
  output$table <- DT::renderDT({
    r <- res()
    e <- r$fitted - r$D
    df <- data.frame(t = seq_along(r$D), Period = r$labels, Demand = r$D)
    if (!is.null(r$extra)) df <- cbind(df, r$extra)
    df$Forecast <- r$fitted
    df$Error <- e
    df$`|Error|` <- abs(e)
    df$`Error^2` <- e^2
    df$`|Error|/D (%)` <- abs(e / r$D) * 100
    df$Used <- ifelse(!is.na(e) & df$t >= r$from, "yes", "")
    dt_show(df, digits = digits, pageLength = 15)
  })
}

ts_factor_table <- function(N, factors, extra = NULL) {
  df <- data.frame(`Season period` = 1:N, `Seasonal factor c` = factors, check.names = FALSE)
  if (!is.null(extra)) df <- cbind(df, extra)
  df
}

plot_factors <- function(f) {
  op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
  b <- barplot(f, names.arg = seq_along(f), col = ifelse(f >= 1, pp_col["orange"], pp_col["teal"]),
               border = NA, las = 1, ylim = c(0, max(f) * 1.2),
               xlab = "Period of the season", ylab = "Factor", main = "Seasonal factors")
  abline(h = 1, lty = 2, col = pp_col["navy"])
  text(b, f, fmt(f, 3), pos = 3, cex = 0.85)
}


# -----------------------------------------------------------------------------
# Aggregate Planning: net demand, plan table and costs
# -----------------------------------------------------------------------------

ap_net_demand <- function(d) {
  nd <- d$D; T <- length(nd)
  nd[1] <- nd[1] - d$I0
  nd[T] <- nd[T] + d$IT
  nd
}

# Build the plan table and the cost of a plan from the decision vectors
ap_build_plan <- function(d, W, P, O = 0, U = 0, S = 0, name = "") {
  T <- length(d$D)
  O <- rep_len(O, T); U <- rep_len(U, T); S <- rep_len(S, T)
  Wprev <- c(d$W0, W[-T])
  H <- pmax(0, W - Wprev); F <- pmax(0, Wprev - W)
  I <- d$I0 + cumsum(P + S - d$D)
  regular <- d$Kn * W
  plan <- data.frame(Period = d$periods, Demand = d$D, Days = d$n, `K n_t` = d$Kn,
                     Workers = W, Hired = H, Fired = F, `Regular capacity` = regular,
                     Production = P, Overtime = O, Idle = U, Subcontract = S,
                     Inventory = I, `Cum. production` = d$I0 + cumsum(P + S),
                     `Cum. demand` = cumsum(d$D) + c(rep(0, T - 1), d$IT),
                     check.names = FALSE)
  costs <- c(Hiring = d$cH * sum(H), Firing = d$cF * sum(F),
             Holding = d$cI * sum(pmax(I, 0)), `Regular time` = d$cR * sum(P),
             Overtime = d$cO * sum(O), `Idle time` = d$cU * sum(U),
             Subcontracting = d$cS * sum(S))
  short <- any(I < -1e-6) || I[T] < d$IT - 1e-6
  list(name = name, plan = plan, costs = costs, total = sum(costs), shortage = short,
       W = W, H = H, F = F, P = P, I = I, O = O, U = U, S = S)
}

ap_cost_table <- function(...) {
  plans <- list(...)
  plans <- plans[!vapply(plans, is.null, logical(1))]
  items <- names(plans[[1]]$costs)
  df <- data.frame(`Cost item` = c(items, "TOTAL"), check.names = FALSE)
  for (p in plans) df[[p$name]] <- c(p$costs, p$total)
  # hide rows that are zero in every plan (except total)
  keep <- apply(df[, -1, drop = FALSE], 1, function(r) any(abs(r) > 1e-9))
  keep[length(keep)] <- TRUE
  df[keep, , drop = FALSE]
}

round_prod <- function(x, do) if (do) round(x) else x


# -----------------------------------------------------------------------------
# Facility Layout and Location: matrices, distances, maps
# -----------------------------------------------------------------------------

fl_matrix_df <- function(M, names, corner = "From \\ To") {
  df <- data.frame(names, M, check.names = FALSE); names(df) <- c(corner, names); df
}

# HTML matrix with highlighted cells
html_matrix <- function(M, rn, cn, highlight = NULL, cover_r = integer(0), cover_c = integer(0),
                        assign = NULL, digits = 2, M_big = Inf) {
  hdr <- paste0("<tr><th></th>", paste0("<th>", cn, "</th>", collapse = ""), "</tr>")
  body <- sapply(seq_len(nrow(M)), function(i) {
    cells <- sapply(seq_len(ncol(M)), function(j) {
      v <- M[i, j]
      txt <- if (v >= M_big / 10) "M" else format(round(v, digits), big.mark = ",")
      st <- c()
      if (i %in% cover_r || j %in% cover_c) st <- c(st, "background:#e8f1fa")
      if (i %in% cover_r && j %in% cover_c) st <- c(st, "background:#fbe3cf")
      if (!is.null(highlight) && highlight[i, j]) st <- c(st, "background:#f9c784;font-weight:bold")
      if (!is.null(assign) && assign[i] == j) st <- c(st, "outline:2px solid #c0392b;font-weight:bold")
      if (abs(v) < 1e-9 && is.null(highlight)) st <- c(st, "color:#1f4e79;font-weight:bold")
      sprintf("<td style='%s'>%s</td>", paste(st, collapse = ";"), txt)
    })
    paste0("<tr><th>", rn[i], "</th>", paste(cells, collapse = ""), "</tr>")
  })
  HTML(paste0("<table class='table table-sm table-bordered mat'>", hdr, paste(body, collapse = ""), "</table>"))
}

# Facility location
loc_dist <- function(x1, y1, x2, y2, metric = "rectilinear") {
  if (metric == "euclidean") sqrt((x1 - x2)^2 + (y1 - y2)^2)
  else if (metric == "chebyshev") pmax(abs(x1 - x2), abs(y1 - y2))
  else abs(x1 - x2) + abs(y1 - y2)
}

plot_points_map <- function(x, y, w, labels, extra = NULL, main = "Map") {
  op <- par(mar = c(4, 4, 2.5, 1)); on.exit(par(op))
  ex <- if (!is.null(extra)) extra else data.frame(x = numeric(), y = numeric())
  plot(x, y, pch = 19, cex = 1 + 3 * w / max(w), col = adjustcolor(pp_col["navy"], 0.7),
       xlim = range(x, ex$x) + c(-1, 1), ylim = range(y, ex$y) + c(-1, 1), las = 1,
       xlab = "x", ylab = "y", main = main, asp = 1)
  grid(col = "grey85")
  text(x, y, labels, pos = 3, cex = 0.8)
}

minimax_rect <- function(a, b) {
  s <- a + b; t <- -a + b
  c1 <- min(s); c2 <- max(s); c3 <- min(t); c4 <- max(t)
  c5 <- max(c2 - c1, c4 - c3)
  p1 <- c((c1 - c3) / 2, (c1 + c3 + c5) / 2)
  p2 <- c((c2 - c4) / 2, (c2 + c4 - c5) / 2)
  list(c = c(c1 = c1, c2 = c2, c3 = c3, c4 = c4, c5 = c5), p1 = p1, p2 = p2, z = c5 / 2,
       table = data.frame(a = a, b = b, `a + b` = s, `-a + b` = t, check.names = FALSE))
}


# -----------------------------------------------------------------------------
# Inventory Planning: time units, holding cost, EOQ, downloads, item picker
# -----------------------------------------------------------------------------

time_units <- c("day", "week", "month", "year")

# how many time units are in one year
per_year <- function(unit, wd = 250, wpy = 52) {
  switch(unit, day = wd, week = wpy, month = 12, year = 1)
}

unit_label <- function(unit, x = 2) if (x == 1) unit else paste0(unit, "s")

eoq_policy <- function(K, lambda, h, tau = 0, c = 0, SS = 0) {
  Q <- sqrt(2 * K * lambda / h)
  cost <- function(q) c(Ordering = K * lambda / q, Holding = h * (q / 2 + SS),
                        Purchase = c * lambda)
  Qr <- ceiling(Q - 1e-9)
  T <- Q / lambda; Tr <- Qr / lambda
  n_way <- floor(tau / Tr + 1e-9)                       # orders already on the way
  R <- lambda * (tau - n_way * Tr) + SS
  list(Q = Q, Qr = Qr, T = T, Tr = Tr, N = lambda / Q, Nr = lambda / Qr,
       cost = cost(Q), cost_r = cost(Qr), n_way = n_way, R = R, Rr = ceiling(R - 1e-9),
       tau = tau, SS = SS, lambda = lambda)
}

inv_time_ui <- function(ns, demand_default = "year", lead_default = "week") {
  tagList(
    fluidRow(column(6, selectInput(ns("d_unit"), "Demand per", time_units, selected = demand_default)),
             column(6, selectInput(ns("l_unit"), "Lead time in", time_units, selected = lead_default))),
    numericInput(ns("wd"), "Working days per year", 250, min = 1)
  )
}

inv_holding_ui <- function(ns, h = 2, I = 0.25, mode = "h") {
  tagList(
    radioButtons(ns("h_mode"), "Holding cost", c("h ($ per unit per year)" = "h", "I x c (interest rate x unit cost)" = "Ic"),
                 selected = mode),
    conditionalPanel(sprintf("input['%s'] == 'h'", ns("h_mode")),
      numericInput(ns("h"), "h ($/unit/year)", h, min = 0)),
    conditionalPanel(sprintf("input['%s'] == 'Ic'", ns("h_mode")),
      numericInput(ns("I"), "I (annual interest rate, e.g. 0.25)", I, min = 0, step = 0.01))
  )
}

inv_h <- function(input, c) if (input$h_mode == "h") input$h else input$I * c

period_text <- function(T_years, unit, wd) {
  u <- if (unit == "year") "week" else unit
  v <- T_years * per_year(u, wd)
  sprintf("%s %s", fmt(v, 1), unit_label(u, v))
}

dl_buttons <- function(ns, id) {
  div(class = "dl-buttons",
      downloadButton(ns(paste0(id, "_csv")), "Download CSV", class = "btn-sm"),
      downloadButton(ns(paste0(id, "_xlsx")), "Download Excel", class = "btn-sm"))
}

dl_handlers <- function(output, id, data_fun, name) {
  output[[paste0(id, "_csv")]] <- downloadHandler(
    filename = function() paste0(name, ".csv"),
    content = function(file) utils::write.csv(data_fun(), file, row.names = FALSE))
  output[[paste0(id, "_xlsx")]] <- downloadHandler(
    filename = function() paste0(name, ".xlsx"),
    content = function(file) writexl::write_xlsx(data_fun(), file))
}

inv_item_picker_ui <- function(ns) {
  tagList(radioButtons(ns("src"), "Input", c("Manual" = "manual", "Item from the ABC item list" = "item"), inline = TRUE),
          conditionalPanel(sprintf("input['%s'] == 'item'", ns("src")), uiOutput(ns("item_ui"))))
}

inv_item_picker_server <- function(input, output, session, inv_items) {
  output$item_ui <- renderUI({
    it <- inv_items(); selectInput(session$ns("item"), "Item", it$Item)
  })
  observeEvent(list(input$item, input$src), {
    req(input$src == "item", input$item)
    it <- inv_items(); r <- it[it$Item == input$item, ][1, ]
    updateSelectInput(session, "d_unit", selected = "year")
    updateNumericInput(session, "lambda", value = r$Demand)
    updateNumericInput(session, "c", value = r$Cost)
    updateNumericInput(session, "K", value = r$K)
    updateRadioButtons(session, "h_mode", selected = "Ic")
    updateNumericInput(session, "I", value = r$I)
    updateSelectInput(session, "l_unit", selected = "day")
    updateNumericInput(session, "tau", value = r$L)
  })
}
