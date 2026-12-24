# =============================================================================
# Topic: Cellular layout - rank order clustering (extra module)
# Chapter 10 Facility Layout (group technology) - extra module
# Menu: Facility Layout > Rank order clustering
#
# Read rows as binary numbers and sort; then columns; repeat until nothing changes
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

# Rank order clustering (machine-part matrix, 0/1)
rank_order_clustering <- function(M, max_iter = 20) {
  hist <- list()
  for (it in 1:max_iter) {
    old <- M
    rv <- M %*% (2^((ncol(M) - 1):0))
    M <- M[order(-rv), , drop = FALSE]
    cv <- (2^((nrow(M) - 1):0)) %*% M
    M <- M[, order(-cv), drop = FALSE]
    hist[[it]] <- M
    if (identical(dimnames(old), dimnames(M))) break
  }
  list(M = M, iterations = length(hist))
}

# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

rank_order_clustering_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      helpText("Enter 1 when a part needs a machine, 0 otherwise (empty cells are not counted as 0). Rows = parts, columns = machines."),
      helpText("Rank order clustering reads each row (and then each column) as a binary number, sorts, and repeats until nothing changes.")
    ),
    mainPanel(width = 9,
      page_header("Cellular layout - rank order clustering", "Group parts and machines into cells (group technology)."),
      edit_table_ui(ns("tbl"), cols = TRUE),
      uiOutput(ns("summary")),
      uiOutput(ns("result"))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

rank_order_clustering_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    tbl <- edit_table_server("tbl", fl_empty_matrix(2, corner = "Part", prefix = "M"), col_prefix = "M")
    calc <- reactive({
      M <- table_to_matrix(tbl()); M[M != 0] <- 1
      validate(need(nrow(M) >= 2 && ncol(M) >= 2, "Enter at least two parts and two machines."))
      rank_order_clustering(M)
    })
    output$summary <- renderUI(summary_box(sprintf("Stable after %d iteration(s). Look for blocks of 1s on the diagonal: each block is a cell; 1s outside the blocks are exceptional elements.",
                                                   calc()$iterations)))
    output$result <- renderUI({
      M <- calc()$M
      html_matrix(M, rownames(M), colnames(M), highlight = M == 1, digits = 0)
    })
  })
}
