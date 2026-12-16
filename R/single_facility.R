# =============================================================================
# Topic: Single new facility: median rule and Weiszfeld
# Chapter 10 Facility Location (Examples 10.5, 10.8) - Assignment 4
# Menu: Facility Location > Single new facility
#
# Rectilinear: sort coordinates, x* = first coordinate whose cumulative weight >= W/2 (same for y)
# Euclidean (Weiszfeld): g_i = w_i / d_i,  x = sum a_i g_i / sum g_i,  y = sum b_i g_i / sum g_i
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

# weighted median for one coordinate
weighted_median <- function(a, w, names) {
  o <- order(a); cw <- cumsum(w[o]); half <- sum(w) / 2
  k <- which(cw >= half - 1e-12)[1]
  opt <- a[o][k]
  interval <- if (abs(cw[k] - half) < 1e-9 && k < length(a)) c(a[o][k], a[o][k + 1]) else c(opt, opt)
  list(table = data.frame(Point = names[o], Coordinate = a[o], Weight = w[o], `Cum. weight` = cw,
                          check.names = FALSE),
       opt = opt, interval = interval, half = half)
}

weiszfeld <- function(a, b, w, x0, y0, tol = 1e-4, max_iter = 200) {
  f <- function(x, y) sum(w * sqrt((x - a)^2 + (y - b)^2))
  rows <- list(); x <- x0; y <- y0
  for (k in 0:max_iter) {
    d <- sqrt((x - a)^2 + (y - b)^2)
    if (any(d < 1e-12)) { rows[[length(rows) + 1]] <- data.frame(k = k, x = x, y = y, Cost = f(x, y), Note = "on an existing point"); break }
    g <- w / d
    xn <- sum(a * g) / sum(g); yn <- sum(b * g) / sum(g)
    rows[[length(rows) + 1]] <- data.frame(k = k, x = x, y = y, Cost = f(x, y), Note = "")
    if (abs(xn - x) < tol && abs(yn - y) < tol) { x <- xn; y <- yn
      rows[[length(rows) + 1]] <- data.frame(k = k + 1, x = x, y = y, Cost = f(x, y), Note = "converged"); break }
    x <- xn; y <- yn
  }
  list(x = x, y = y, cost = f(x, y), iterations = do.call(rbind, rows))
}

# first Weiszfeld step in detail (table as in Example 10.8)
weiszfeld_detail <- function(a, b, w, x0, y0, names) {
  d <- sqrt((x0 - a)^2 + (y0 - b)^2); g <- w / d
  data.frame(Point = names, a = a, b = b, w = w, d_i = d, `g_i = w/d` = g, `a g` = a * g,
             `b g` = b * g, check.names = FALSE)
}

loc_single_example <- data.frame(Point = c("Business", "Education", "Engineering", "Humanities", "Law", "Science"),
                                 a = c(5, 8, 0, 6, 14, 10), b = c(13, 18, 0, 3, 20, 12),
                                 w = c(31, 28, 19, 53, 32, 41))


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

single_facility_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      numericInput(ns("tol"), "Weiszfeld stopping tolerance", 0.0001, min = 1e-8, step = 0.0001),
      numericInput(ns("maxit"), "Maximum iterations", 200, min = 1),
      textInput(ns("alts"), "Evaluate alternative sites (x,y; x,y)", "8,4; 5,6; 4,2"),
      radioButtons(ns("contour"), "Contour lines of", c("Rectilinear cost" = "rectilinear",
                                                        "Euclidean cost" = "euclidean"))
    ),
    mainPanel(width = 9,
      page_header("Single new facility", "Minisum location: rectilinear (median rule) and Euclidean (Weiszfeld) - University of the Far West."),
      edit_table_ui(ns("tbl")),
      uiOutput(ns("summary")),
      tabsetPanel(
        tabPanel("Rectilinear (median rule)",
          fluidRow(column(6, h5("x sorted"), tableOutput(ns("xt"))), column(6, h5("y sorted"), tableOutput(ns("yt")))),
          h5("Alternative sites"), tableOutput(ns("alt_tab"))),
        tabPanel("Euclidean (Weiszfeld)",
          h5("First iteration from the gravity solution"), tableOutput(ns("w1")),
          h5("Iterations"), DT::DTOutput(ns("witer"))),
        tabPanel("Map and contours", plotOutput(ns("map"), height = "460px")),
        tabPanel("Compare objectives", tableOutput(ns("cmp"))),
        tabPanel("Method", formula_box(
          p("Rectilinear: $$\\min f(x,y) = \\sum_i w_i(|x - a_i| + |y - b_i|)$$ x and y are solved separately: sort the coordinates, add the weights, and take the first coordinate where the cumulative weight reaches half of the total weight."),
          p("Gravity (squared Euclidean): $$x = \\frac{\\sum w_i a_i}{\\sum w_i}, \\; y = \\frac{\\sum w_i b_i}{\\sum w_i}$$"),
          p("Euclidean (Weiszfeld): $$g_i = \\frac{w_i}{d_i(x_k, y_k)}, \\quad x_{k+1} = \\frac{\\sum a_i g_i}{\\sum g_i}, \\quad y_{k+1} = \\frac{\\sum b_i g_i}{\\sum g_i}$$ starting from the gravity solution.")))
      )
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

single_facility_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    tbl <- edit_table_server("tbl", loc_single_example)
    calc <- reactive({
      df <- tbl(); nm <- as.character(df[[1]]); a <- parse_num(df[[2]]); b <- parse_num(df[[3]]); w <- parse_num(df[[4]])
      validate(need(all(!is.na(c(a, b, w))), "Enter a, b and w for every point."),
               need(all(w >= 0) && sum(w) > 0, "Weights must be non-negative."))
      mx <- weighted_median(a, w, nm); my <- weighted_median(b, w, nm)
      x0 <- sum(w * a) / sum(w); y0 <- sum(w * b) / sum(w)
      ws <- weiszfeld(a, b, w, x0, y0, input$tol, input$maxit)
      frect <- function(x, y) sum(w * (abs(x - a) + abs(y - b)))
      feuc <- function(x, y) sum(w * sqrt((x - a)^2 + (y - b)^2))
      list(nm = nm, a = a, b = b, w = w, mx = mx, my = my, x0 = x0, y0 = y0, ws = ws,
           frect = frect, feuc = feuc)
    })
    output$summary <- renderUI({
      r <- calc()
      xs <- if (diff(r$mx$interval) > 0) sprintf("any x in [%s, %s]", r$mx$interval[1], r$mx$interval[2]) else fmt(r$mx$opt, 2)
      ys <- if (diff(r$my$interval) > 0) sprintf("any y in [%s, %s]", r$my$interval[1], r$my$interval[2]) else fmt(r$my$opt, 2)
      summary_box(sprintf("Rectilinear optimum: x* = %s, y* = %s (W/2 = %s), total weighted distance = %s. Euclidean optimum (Weiszfeld): (%s, %s), cost %s.",
                          xs, ys, fmt(r$mx$half, 1), fmt(r$frect(r$mx$opt, r$my$opt), 2),
                          fmt(r$ws$x, 3), fmt(r$ws$y, 3), fmt(r$ws$cost, 2)))
    })
    hl <- function(tb, opt) {
      tb$Note <- ""
      k <- which(tb$`Cum. weight` >= sum(tb$Weight) / 2 - 1e-12)[1]
      tb$Note[k] <- "first cum. weight >= W/2 -> optimum"
      tb
    }
    output$xt <- renderTable(hl(calc()$mx$table, calc()$mx$opt), digits = 2)
    output$yt <- renderTable(hl(calc()$my$table, calc()$my$opt), digits = 2)
    alts <- reactive({
      s <- trimws(strsplit(input$alts, ";")[[1]]); s <- s[s != ""]
      do.call(rbind, lapply(s, function(z) { v <- parse_num(strsplit(z, ",")[[1]]); if (length(v) == 2 && !anyNA(v)) data.frame(x = v[1], y = v[2]) }))
    })
    output$alt_tab <- renderTable({
      r <- calc(); al <- rbind(data.frame(x = r$mx$opt, y = r$my$opt), alts())
      data.frame(Site = c("Optimum", paste("Alternative", seq_len(nrow(al) - 1))), x = al$x, y = al$y,
                 `f(x, y) rectilinear` = mapply(r$frect, al$x, al$y), check.names = FALSE)
    }, digits = 2)
    output$w1 <- renderTable({
      r <- calc(); wd <- weiszfeld_detail(r$a, r$b, r$w, r$x0, r$y0, r$nm)
      rbind(wd, data.frame(Point = "Sum", a = NA, b = NA, w = sum(r$w), d_i = NA, `g_i = w/d` = sum(wd$`g_i = w/d`),
                           `a g` = sum(wd$`a g`), `b g` = sum(wd$`b g`), check.names = FALSE))
    }, digits = 3, na = "")
    output$witer <- DT::renderDT(dt_show(calc()$ws$iterations, 4, pageLength = 15))
    output$map <- renderPlot({
      r <- calc()
      xr <- range(r$a) + c(-2, 2); yr <- range(r$b) + c(-2, 2)
      gx <- seq(xr[1], xr[2], length.out = 120); gy <- seq(yr[1], yr[2], length.out = 120)
      f <- if (input$contour == "rectilinear") r$frect else r$feuc
      z <- outer(gx, gy, Vectorize(f))
      op <- par(mar = c(4, 4, 2.5, 1)); on.exit(par(op))
      contour(gx, gy, z, nlevels = 14, col = "grey60", las = 1, xlab = "x", ylab = "y", asp = 1,
              main = sprintf("Iso-cost contour lines (%s)", input$contour))
      points(r$a, r$b, pch = 19, cex = 1 + 3 * r$w / max(r$w), col = adjustcolor(pp_col["navy"], 0.7))
      text(r$a, r$b, r$nm, pos = 3, cex = 0.8)
      lines(r$ws$iterations$x, r$ws$iterations$y, col = pp_col["teal"], lwd = 2)
      points(r$mx$opt, r$my$opt, pch = 15, cex = 2, col = pp_col["red"])
      points(r$x0, r$y0, pch = 18, cex = 2.2, col = pp_col["orange"])
      points(r$ws$x, r$ws$y, pch = 17, cex = 2, col = pp_col["teal"])
      legend("bottomright", bty = "n", pch = c(15, 18, 17), col = pp_col[c("red", "orange", "teal")],
             legend = c("Rectilinear optimum", "Gravity (start)", "Euclidean optimum"))
    })
    output$cmp <- renderTable({
      r <- calc(); mm <- minimax_rect(r$a, r$b)
      data.frame(Objective = c("Minisum", "Gravity", "Minisum", "Minimax"),
                 Distance = c("rectilinear", "squared Euclidean", "Euclidean", "rectilinear"),
                 `Optimal location` = c(sprintf("(%s, %s)", fmt(r$mx$opt), fmt(r$my$opt)),
                                        sprintf("(%s, %s)", fmt(r$x0), fmt(r$y0)),
                                        sprintf("(%s, %s)", fmt(r$ws$x, 3), fmt(r$ws$y, 3)),
                                        sprintf("segment (%s, %s) - (%s, %s)", fmt(mm$p1[1]), fmt(mm$p1[2]), fmt(mm$p2[1]), fmt(mm$p2[2]))),
                 check.names = FALSE)
    })
  })
}
