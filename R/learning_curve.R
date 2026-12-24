# =============================================================================
# Topic: Learning curve
# Nahmias, Chapter 1 (Section 1.10, Example 1.1) - extra module
# Menu: Strategy > Learning curve
#
# Y(u) = a u^(-b),  b = -ln(L) / ln(2)
# ln Y = ln a - b ln u  (a and b fitted by least squares on the logs)
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

lc_cols <- c("Cumulative units", "Hours for next unit")


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

learning_curve_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      radioButtons(ns("mode"), "Learning curve", c("Fit from past data" = "fit", "Enter a and L directly" = "direct")),
      conditionalPanel(sprintf("input['%s'] == 'direct'", ns("mode")),
        numericInput(ns("a"), "Hours for the first unit (a)", NA, min = 0),
        numericInput(ns("L"), "Learning rate L (e.g. 0.80 = 80%)", NA, min = 0.01, max = 1, step = 0.01)),
      numericInput(ns("u"), "Hours for unit number u (optional)", NA, min = 1),
      numericInput(ns("total"), "Total hours for the first N units, N = (optional)", NA, min = 1)
    ),
    mainPanel(width = 9,
      page_header("Learning curve", "Y(u) = a u^(-b): each doubling of cumulative output multiplies the unit time by L."),
      conditionalPanel(sprintf("input['%s'] == 'fit'", ns("mode")), edit_table_ui(ns("tbl"))),
      uiOutput(ns("summary")),
      fluidRow(column(6, plotOutput(ns("p1"), height = "300px")), column(6, plotOutput(ns("p2"), height = "300px"))),
      formula_box(p("$$Y(u) = a u^{-b}, \\quad b = -\\frac{\\ln L}{\\ln 2}, \\quad \\ln Y = \\ln a - b \\ln u$$"),
                  p("a and b are fitted by least squares on the logs (Appendix 2-B)."))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

learning_curve_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    tbl <- edit_table_server("tbl", empty_table(lc_cols, text = integer(0)), text_cols = integer(0))
    calc <- reactive({
      if (input$mode == "fit") {
        df <- tbl()
        validate_table(df, names(df)[1:2])
        u <- parse_num(df[[1]]); y <- parse_num(df[[2]])
        validate(need(all(u > 0) && all(y > 0) && length(u) >= 2,
                      "Enter at least two positive (units, hours) pairs."))
        fit <- stats::lm(log(y) ~ log(u)); a <- exp(coef(fit)[1]); b <- -coef(fit)[2]
        list(a = unname(a), b = unname(b), L = exp(-b * log(2)), u = u, y = y, r2 = summary(fit)$r.squared)
      } else {
        validate_inputs(list(a = input$a, L = input$L))
        validate(need(isTRUE(input$a > 0) && isTRUE(input$L > 0 && input$L <= 1), "Enter a > 0 and 0 < L <= 1."))
        list(a = input$a, b = -log(input$L) / log(2), L = input$L, u = NULL, y = NULL, r2 = NA)
      }
    })
    output$summary <- renderUI({
      r <- calc(); Y <- function(u) r$a * u^(-r$b)
      summary_box(paste0(
        sprintf("Y(u) = %s u^(-%s): a %s%% learning curve%s.", fmt(r$a, 3), fmt(r$b, 5), fmt(100 * r$L, 1),
                if (!is.na(r$r2)) sprintf(" (R^2 = %s)", fmt(r$r2, 3)) else ""),
        if (isTRUE(input$u >= 1)) sprintf(" Unit %s takes %s hours.", fmt(input$u, 0), fmt(Y(input$u), 4)) else "",
        if (isTRUE(input$total >= 1)) sprintf(" The first %s units take %s hours in total.",
                                              fmt(input$total, 0), fmt(sum(Y(1:input$total)), 2)) else ""))
    })
    curve_pts <- reactive({ r <- calc(); umax <- max(c(r$u, input$u, input$total, 100), na.rm = TRUE)
      u <- exp(seq(0, log(umax), length.out = 200)); list(u = u, y = r$a * u^(-r$b)) })
    output$p1 <- renderPlot({
      r <- calc(); cp <- curve_pts()
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      plot(cp$u, cp$y, type = "l", lwd = 2, col = pp_col["navy"], las = 1, xlab = "Cumulative units u",
           ylab = "Hours per unit", main = "Learning curve")
      if (!is.null(r$u)) points(r$u, r$y, pch = 19, col = pp_col["orange"])
    })
    output$p2 <- renderPlot({
      r <- calc(); cp <- curve_pts()
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      plot(cp$u, cp$y, type = "l", log = "xy", lwd = 2, col = pp_col["navy"], las = 1,
           xlab = "Cumulative units u (log)", ylab = "Hours per unit (log)", main = "Log-log plot: a straight line")
      if (!is.null(r$u)) points(r$u, r$y, pch = 19, col = pp_col["orange"])
    })
  })
}
