# =============================================================================
# Topic: From-to chart
# Chapter 10 Facility Layout (Example 10.2) - Assignment 4
# Menu: Facility Layout > From-to chart
#
# Cost matrix = trips x distance x cost per unit distance; row, column and grand totals
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

fl_depts <- c("Saws", "Milling", "Punch press", "Drills", "Lathes", "Sanders")

fl_trips_example <- function() fl_matrix_df(matrix(c(
  0, 43, 26, 14, 40, 0,
  0, 0, 75, 60, 0, 23,
  0, 0, 0, 0, 45, 16,
  0, 22, 0, 0, 28, 0,
  0, 45, 0, 30, 0, 60,
  0, 12, 0, 0, 0, 0), 6, byrow = TRUE), fl_depts)

fl_dist_example <- function() fl_matrix_df(matrix(c(
  0, 18, 40, 30, 65, 24,
  18, 0, 38, 75, 16, 30,
  40, 38, 0, 22, 38, 12,
  30, 75, 22, 0, 50, 46,
  65, 16, 38, 50, 0, 60,
  24, 30, 12, 46, 60, 0), 6, byrow = TRUE), fl_depts)

fl_routing_example <- data.frame(Component = c("1", "2", "3"), `Quantity per day` = c(30, 12, 7),
                                 Routing = c("A-C-B-D-E", "A-B-D-E", "A-C-D-B-E"),
                                 `Size factor` = c(1, 1, 2), check.names = FALSE)


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

from_to_chart_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      numericInput(ns("u"), "Cost per unit distance ($)", 0.2, min = 0, step = 0.01),
      numericInput(ns("top"), "Highlight the largest cells", 3, min = 0, step = 1),
      helpText("Rows = where the load starts, columns = where it goes. The two matrices must have the same departments in the same order.")
    ),
    mainPanel(width = 9,
      page_header("From-to chart", "Materials handling cost = trips x distance x cost per unit distance (Example 10.2)."),
      tabsetPanel(
        tabPanel("Trips", edit_table_ui(ns("trips"), cols = TRUE)),
        tabPanel("Distances", edit_table_ui(ns("dist"), cols = TRUE)),
        tabPanel("Cost matrix", uiOutput(ns("summary")), DT::DTOutput(ns("cost")),
                 plotOutput(ns("bars"), height = "280px")),
        tabPanel("Build trips from routings",
          helpText("Each routing (e.g. A-C-B-D-E) is split into consecutive pairs; quantity x size factor is added to each pair. Department names must match the trips matrix."),
          edit_table_ui(ns("routing")),
          h5("Equivalent moves per day"), DT::DTOutput(ns("moves")),
          actionButton(ns("use_moves"), "Use these as the trips matrix", icon = icon("arrow-right"),
                       class = "btn-primary btn-sm"))
      )
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

from_to_chart_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    trips_init <- reactiveVal(fl_trips_example())
    trips <- edit_table_server("trips", trips_init)
    dist <- edit_table_server("dist", fl_dist_example())
    routing <- edit_table_server("routing", fl_routing_example)

    calc <- reactive({
      Tm <- table_to_matrix(trips()); Dm <- table_to_matrix(dist())
      validate(need(all(dim(Tm) == dim(Dm)), "Trips and distances must have the same size."),
               need(nrow(Tm) == ncol(Tm), "The matrices must be square (same departments in rows and columns)."),
               need(all(Tm >= 0) && all(Dm >= 0), "Values must be non-negative."))
      Cm <- Tm * Dm * input$u
      list(C = Cm, names = rownames(Tm))
    })
    output$summary <- renderUI({
      r <- calc(); C <- r$C; k <- min(input$top, sum(C > 0))
      o <- order(C, decreasing = TRUE)[seq_len(k)]
      idx <- arrayInd(o, dim(C))
      txt <- paste(sprintf("%s -> %s: %s", r$names[idx[, 1]], r$names[idx[, 2]], fmt_money(C[o])), collapse = "; ")
      summary_box(sprintf("Total materials handling cost = %s per day. Largest cells: %s. Move these pairs closer.",
                          fmt_money(sum(C)), txt))
    })
    output$cost <- DT::renderDT({
      r <- calc(); C <- r$C
      df <- data.frame(`From \\ To` = r$names, C, Total = rowSums(C), check.names = FALSE)
      names(df)[2:(ncol(C) + 1)] <- r$names
      df <- rbind(df, data.frame(`From \\ To` = "Total", t(colSums(C)), Total = sum(C), check.names = FALSE,
                                 row.names = NULL) |> setNames(names(df)))
      k <- min(input$top, sum(C > 0))
      thr <- if (k > 0) sort(C, decreasing = TRUE)[k] else Inf
      tb <- dt_show(df, 2, highlight_last = TRUE)
      DT::formatStyle(tb, r$names, backgroundColor = DT::styleInterval(thr - 1e-9, c("", "#f9c784")))
    })
    output$bars <- renderPlot({
      r <- calc(); C <- r$C
      op <- par(mar = c(4, 7, 2.5, 1), mfrow = c(1, 2)); on.exit(par(op))
      barplot(rev(rowSums(C)), names.arg = rev(r$names), horiz = TRUE, las = 1, col = pp_col["navy"],
              border = NA, main = "Row totals (from)")
      barplot(rev(colSums(C)), names.arg = rev(r$names), horiz = TRUE, las = 1, col = pp_col["orange"],
              border = NA, main = "Column totals (to)")
    })
    moves <- reactive({
      rt <- routing(); depts <- rownames(table_to_matrix(trips()))
      M <- matrix(0, length(depts), length(depts), dimnames = list(depts, depts))
      bad <- c()
      for (k in seq_len(nrow(rt))) {
        st <- trimws(strsplit(as.character(rt[[3]][k]), "-")[[1]])
        q <- parse_num(rt[[2]][k]) * (if (ncol(rt) >= 4) parse_num(rt[[4]][k]) else 1)
        if (length(st) < 2 || is.na(q)) next
        for (s in 1:(length(st) - 1)) {
          if (!(st[s] %in% depts) || !(st[s + 1] %in% depts)) { bad <- c(bad, st[s], st[s + 1]); next }
          M[st[s], st[s + 1]] <- M[st[s], st[s + 1]] + q
        }
      }
      list(M = M, bad = setdiff(unique(bad), depts))
    })
    output$moves <- DT::renderDT({
      m <- moves()
      validate(need(length(m$bad) == 0, sprintf("Unknown departments in the routings: %s. Rename the trips matrix departments first (e.g. A, B, C, D, E).",
                                                paste(m$bad, collapse = ", "))))
      dt_show(fl_matrix_df(m$M, rownames(m$M)), 0)
    })
    observeEvent(input$use_moves, {
      m <- moves(); if (length(m$bad) == 0) trips_init(fl_matrix_df(m$M, rownames(m$M)))
    })
  })
}
