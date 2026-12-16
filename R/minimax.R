# =============================================================================
# Topic: Minimax location (rectilinear) - extra module
# Chapter 10 Facility Location (Example 10.6) - extra module
# Menu: Facility Location > Minimax location
#
# c1..c4 = min / max of (a + b) and (-a + b),  c5 = max(c2 - c1, c4 - c3)
# Optimal segment between 1/2(c1 - c3, c1 + c3 + c5) and 1/2(c2 - c4, c2 + c4 - c5); z* = c5 / 2
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

loc_minimax_example <- data.frame(Point = paste0("P", 1:8), a = c(0, 4, 8, 10, 4, 2, 6, 8),
                                  b = c(0, 6, 2, 4, 8, 4, 4, 8))


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

minimax_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      helpText("Minimize the largest rectilinear distance to any existing facility - for emergency services (fire stations, paramedics).")
    ),
    mainPanel(width = 9,
      page_header("Minimax location (rectilinear)", "Every point on the segment between (x1, y1) and (x2, y2) is optimal."),
      edit_table_ui(ns("tbl")),
      uiOutput(ns("summary")),
      fluidRow(column(5, tableOutput(ns("tab")), tableOutput(ns("cs"))),
               column(7, plotOutput(ns("plot"), height = "380px"))),
      formula_box(p("$$c_1 = \\min(a_i + b_i),\\; c_2 = \\max(a_i + b_i),\\; c_3 = \\min(-a_i + b_i),\\; c_4 = \\max(-a_i + b_i),\\; c_5 = \\max(c_2 - c_1, c_4 - c_3)$$"),
                  p("$$(x_1,y_1) = \\tfrac12(c_1 - c_3,\\; c_1 + c_3 + c_5), \\quad (x_2, y_2) = \\tfrac12(c_2 - c_4,\\; c_2 + c_4 - c_5), \\quad z^* = c_5/2$$"))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

minimax_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    tbl <- edit_table_server("tbl", loc_minimax_example)
    calc <- reactive({
      df <- tbl(); a <- parse_num(df[[2]]); b <- parse_num(df[[3]])
      validate(need(all(!is.na(c(a, b))), "Enter a and b for every point."))
      c(minimax_rect(a, b), list(nm = as.character(df[[1]]), a = a, b = b))
    })
    output$summary <- renderUI({
      r <- calc()
      summary_box(sprintf("Optimal segment from (%s, %s) to (%s, %s); the largest distance is c5/2 = %s.",
                          fmt(r$p1[1]), fmt(r$p1[2]), fmt(r$p2[1]), fmt(r$p2[2]), fmt(r$z)))
    })
    output$tab <- renderTable(cbind(Point = calc()$nm, calc()$table), digits = 2)
    output$cs <- renderTable(as.data.frame(t(calc()$c)), digits = 2)
    output$plot <- renderPlot({
      r <- calc(); z <- r$z
      op <- par(mar = c(4, 4, 2.5, 1)); on.exit(par(op))
      plot(r$a, r$b, pch = 19, col = pp_col["navy"], asp = 1, las = 1, xlab = "x", ylab = "y",
           xlim = range(r$a, r$p1[1] - z, r$p2[1] + z), ylim = range(r$b, r$p1[2] - z, r$p2[2] + z),
           main = "Optimal segment and its distance diamonds")
      grid(col = "grey85"); text(r$a, r$b, r$nm, pos = 3, cex = 0.8)
      for (p in list(r$p1, r$p2)) polygon(p[1] + c(z, 0, -z, 0), p[2] + c(0, z, 0, -z),
                                          border = adjustcolor(pp_col["orange"], 0.8), lty = 2)
      segments(r$p1[1], r$p1[2], r$p2[1], r$p2[2], lwd = 4, col = pp_col["red"])
      points(rbind(r$p1, r$p2), pch = 15, cex = 1.6, col = pp_col["red"])
    })
  })
}
