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

# empty starting tables (the user adds rows and columns or uploads a file)
fl_routing_cols <- c("Component", "Quantity per day", "Routing", "Size factor")


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

from_to_chart_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      numericInput(ns("u"), "Cost per unit distance ($)", NA, min = 0, step = 0.01),
      numericInput(ns("top"), "Highlight the largest cells", 3, min = 0, step = 1),
      helpText("Rows = where the load starts, columns = where it goes. The two matrices must have the same departments in the same order.")
    ),
    mainPanel(width = 9,
      page_header("From-to chart", "Materials handling cost = trips x distance x cost per unit distance."),
      tabsetPanel(
        tabPanel("Trips", helpText("First column = department names (rows); one column per destination department, in the same order."),
                 edit_table_ui(ns("trips"), cols = TRUE)),
        tabPanel("Distances", helpText("Same departments and order as the trips matrix."),
                 edit_table_ui(ns("dist"), cols = TRUE)),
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
    trips <- edit_table_server("trips", fl_empty_matrix(), col_prefix = "To")
    dist <- edit_table_server("dist", fl_empty_matrix(), col_prefix = "To")
    routing <- edit_table_server("routing", empty_table(fl_routing_cols, text = c(1, 3)), text_cols = c(1, 3))

    calc <- reactive({
      validate_inputs(list(`Cost per unit distance` = input$u))
      Tm <- table_to_matrix(trips()); Dm <- table_to_matrix(dist())
      validate(need(all(dim(Tm) == dim(Dm)), "Trips and distances must have the same size."),
               need(nrow(Tm) == ncol(Tm), "The matrices must be square (same departments in rows and columns)."),
               need(all(Tm >= 0) && all(Dm >= 0), "Values must be non-negative."),
               need(!anyDuplicated(rownames(Tm)) && all(rownames(Tm) != ""), "Every department needs a different name in the first column."))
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
      r <- calc(); C <- r$C; nd <- ncol(C)
      df <- data.frame(`From \\ To` = r$names, C, Total = rowSums(C), check.names = FALSE)
      names(df)[2:(nd + 1)] <- r$names
      df <- rbind(df, data.frame(`From \\ To` = "Total", t(colSums(C)), Total = sum(C), check.names = FALSE,
                                 row.names = NULL) |> setNames(names(df)))
      # exactly the k largest cells of the matrix are marked (never the Total row or column)
      k <- min(input$top %||% 0, sum(C > 0))
      flag <- matrix(0, nrow(C), nd)
      if (k > 0) flag[order(C, decreasing = TRUE)[seq_len(k)]] <- 1
      flag <- rbind(flag, 0)
      hl <- paste0(".hl", seq_len(nd))
      for (j in seq_len(nd)) df[[hl[j]]] <- flag[, j]
      tb <- DT::datatable(df, rownames = FALSE, selection = "none", class = "compact stripe hover",
                          options = list(dom = "t", paging = FALSE, ordering = FALSE, scrollX = TRUE,
                                         columnDefs = list(list(visible = FALSE,
                                                                targets = (nd + 2):(2 * nd + 1)))))
      tb <- DT::formatRound(tb, 2:(nd + 2), digits = 2)
      tb <- DT::formatStyle(tb, 1, target = "row", fontWeight = DT::styleEqual("Total", "bold"))
      for (j in seq_len(nd)) {
        tb <- DT::formatStyle(tb, j + 1, valueColumns = hl[j],
                              backgroundColor = DT::styleEqual(1, "#f9c784"))
      }
      tb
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
      rt <- routing()
      validate_table(rt, names(rt)[2:min(4, ncol(rt))])
      stations <- unique(trimws(unlist(strsplit(as.character(rt[[3]]), "-"))))
      depts <- tryCatch(rownames(table_to_matrix(trips())), error = function(e) NULL)
      if (is.null(depts) || all(depts == "")) depts <- sort(stations)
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
      m <- moves(); if (length(m$bad) == 0) trips(fl_matrix_df(m$M, rownames(m$M)))
    })
  })
}
