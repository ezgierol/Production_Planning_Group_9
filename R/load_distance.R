# =============================================================================
# Topic: Load-distance and centre of gravity
# Chapter 10 Facility Location - Assignment 4
# Menu: Facility Location > Load-distance & centre of gravity
#
# ld = sum l_i d_i (rectilinear or Euclidean)
# Centre of gravity: x* = sum l_i x_i / sum l_i,  y* = sum l_i y_i / sum l_i
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

loc_ld_example <- data.frame(Location = c("Cincinnati", "Dayton", "Cleveland", "Toledo", "Lima"),
                             x = c(11, 6, 14, 9, 13), y = c(6, 10, 12, 12, 8), Load = c(15, 20, 30, 25, 40))

loc_cand_example <- data.frame(Candidate = c("Site P", "Site Q"), x = c(12, 10), y = c(9, 10))


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

load_distance_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      radioButtons(ns("metric"), "Distance", c("Rectilinear" = "rectilinear", "Euclidean" = "euclidean")),
      checkboxInput(ns("use_points"), "Use the existing points as candidate sites", TRUE),
      checkboxInput(ns("use_cand"), "Also evaluate the extra candidate sites", FALSE),
      checkboxInput(ns("use_cog"), "Also evaluate the centre of gravity", TRUE)
    ),
    mainPanel(width = 9,
      page_header("Load-distance and centre of gravity", "ld = sum of load x distance; choose the acceptable site with the smallest ld."),
      fluidRow(column(6, h5("Existing points and loads"), edit_table_ui(ns("pts"))),
               column(6, h5("Extra candidate sites"), edit_table_ui(ns("cand")))),
      uiOutput(ns("summary")),
      DT::DTOutput(ns("ld")),
      fluidRow(column(6, h5("Centre of gravity"), tableOutput(ns("cog"))),
               column(6, plotOutput(ns("map"), height = "340px"))),
      formula_box(p("$$ld = \\sum_i l_i d_i, \\qquad x^* = \\frac{\\sum_i l_i x_i}{\\sum_i l_i}, \\quad y^* = \\frac{\\sum_i l_i y_i}{\\sum_i l_i}$$"),
                  p("The centre of gravity is a good starting point but generally not the optimal location for rectilinear or Euclidean distance."))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

load_distance_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    pts <- edit_table_server("pts", loc_ld_example)
    cand <- edit_table_server("cand", loc_cand_example)
    calc <- reactive({
      p <- pts(); nm <- as.character(p[[1]]); x <- parse_num(p[[2]]); y <- parse_num(p[[3]]); l <- parse_num(p[[4]])
      validate(need(all(!is.na(c(x, y, l))), "Enter x, y and load for every point."),
               need(all(l >= 0) && sum(l) > 0, "Loads must be non-negative and not all zero."))
      cx <- sum(l * x) / sum(l); cy <- sum(l * y) / sum(l)
      cands <- data.frame(name = character(), x = numeric(), y = numeric())
      if (input$use_points) cands <- rbind(cands, data.frame(name = nm, x = x, y = y))
      if (input$use_cand) { cd <- cand(); cands <- rbind(cands, data.frame(name = as.character(cd[[1]]),
                                                                    x = parse_num(cd[[2]]), y = parse_num(cd[[3]]))) }
      if (input$use_cog) cands <- rbind(cands, data.frame(name = "Centre of gravity", x = cx, y = cy))
      validate(need(nrow(cands) > 0, "Choose at least one set of candidate sites."))
      M <- t(sapply(seq_len(nrow(cands)), function(k) l * loc_dist(cands$x[k], cands$y[k], x, y, input$metric)))
      if (nrow(cands) == 1) M <- matrix(M, nrow = 1)
      list(nm = nm, x = x, y = y, l = l, cx = cx, cy = cy, cands = cands, M = M, ld = rowSums(M))
    })
    output$summary <- renderUI({
      r <- calc(); b <- which.min(r$ld)
      summary_box(sprintf("Best candidate: %s with ld = %s (%s distance). Centre of gravity = (%s, %s).",
                          r$cands$name[b], fmt(r$ld[b], 1), input$metric, fmt(r$cx, 2), fmt(r$cy, 2)))
    })
    output$ld <- DT::renderDT({
      r <- calc()
      df <- data.frame(Candidate = r$cands$name, x = r$cands$x, y = r$cands$y, r$M, ld = r$ld, check.names = FALSE)
      names(df)[4:(3 + length(r$nm))] <- sprintf("%s (%s)", r$nm, r$l)
      tb <- dt_show(df, 1)
      DT::formatStyle(tb, "ld", backgroundColor = DT::styleEqual(min(r$ld), "#f9c784"), fontWeight = "bold")
    })
    output$cog <- renderTable({
      r <- calc()
      rbind(data.frame(Point = r$nm, l = r$l, x = r$x, `l x` = r$l * r$x, y = r$y, `l y` = r$l * r$y, check.names = FALSE),
            data.frame(Point = "Total", l = sum(r$l), x = NA, `l x` = sum(r$l * r$x), y = NA,
                       `l y` = sum(r$l * r$y), check.names = FALSE))
    }, digits = 2, na = "")
    output$map <- renderPlot({
      r <- calc()
      plot_points_map(r$x, r$y, r$l, r$nm, extra = r$cands, main = "Points (size = load) and sites")
      points(r$cands$x, r$cands$y, pch = 4, lwd = 2, col = pp_col["grey"])
      b <- which.min(r$ld)
      points(r$cx, r$cy, pch = 18, cex = 2.5, col = pp_col["orange"])
      points(r$cands$x[b], r$cands$y[b], pch = 1, cex = 3.5, lwd = 2, col = pp_col["red"])
      legend("bottomright", bty = "n", pch = c(19, 4, 18, 1), col = pp_col[c("navy", "grey", "orange", "red")],
             legend = c("Existing point", "Candidate", "Centre of gravity", "Best candidate"))
    })
  })
}
