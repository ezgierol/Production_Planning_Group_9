# =============================================================================
# Topic: Weighted factor rating
# Chapter 10 Facility Location - Assignment 4
# Menu: Facility Location > Weighted factor rating
#
# Weighted score of a site = sum of weight x score
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

loc_factor_example <- data.frame(Factor = c("Material supply", "Quality of life", "Mild climate", "Labor skills"),
                                 Weight = c(0.1, 0.2, 0.3, 0.4),
                                 `The Neighborhood` = c(5, 9, 10, 3), `Sesame Street` = c(9, 8, 6, 4),
                                 `Ronald's Playhouse` = c(8, 4, 8, 7), check.names = FALSE)


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

factor_rating_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      helpText("Columns: Factor, Weight, then one column per candidate site with its score."),
      checkboxInput(ns("norm"), "Scale the weights to add up to 1", FALSE),
      helpText("Use 'Add column' to add a site; double-click the header cell of a new column is not possible, so rename sites by uploading a file or keep the default names.")
    ),
    mainPanel(width = 9,
      page_header("Weighted factor rating", "Weighted score of a site = sum of weight x score (cookie factory example)."),
      edit_table_ui(ns("tbl"), cols = TRUE),
      uiOutput(ns("summary")),
      fluidRow(column(7, DT::DTOutput(ns("ws"))), column(5, plotOutput(ns("plot"), height = "280px"))),
      h5("Ranking"), tableOutput(ns("rank"))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

factor_rating_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    tbl <- edit_table_server("tbl", loc_factor_example, col_prefix = "Site")
    calc <- reactive({
      df <- tbl()
      validate(need(ncol(df) >= 3, "Enter at least one site column."))
      w <- parse_num(df[[2]]); S <- as.matrix(as.data.frame(lapply(df[, -(1:2), drop = FALSE], parse_num)))
      validate(need(all(!is.na(w)) && all(w >= 0), "Weights must be non-negative numbers."),
               need(all(!is.na(S)), "Every site needs a score for every factor."))
      if (isTRUE(input$norm)) w <- w / sum(w)
      WS <- S * w
      sites <- names(df)[-(1:2)]
      total <- colSums(WS)
      list(df = df, w = w, WS = WS, total = total, sites = sites)
    })
    output$summary <- renderUI({
      r <- calc(); b <- which.max(r$total)
      summary_box(sprintf("Sum of weights = %s. %s has the largest weighted score (%s) and is preferred. Check how sensitive the ranking is to the subjective weights and scores.",
                          fmt(sum(r$w), 2), r$sites[b], fmt(r$total[b], 2)))
    })
    output$ws <- DT::renderDT({
      r <- calc()
      out <- data.frame(Factor = r$df[[1]], Weight = r$w, check.names = FALSE)
      for (k in seq_along(r$sites)) {
        out[[paste(r$sites[k], "score")]] <- parse_num(r$df[[k + 2]])
        out[[paste(r$sites[k], "w x s")]] <- r$WS[, k]
      }
      tot <- out[1, ]; tot[] <- NA; tot$Factor <- "Total"; tot$Weight <- sum(r$w)
      for (k in seq_along(r$sites)) tot[[paste(r$sites[k], "w x s")]] <- r$total[k]
      dt_show(rbind(out, tot), 2, highlight_last = TRUE)
    })
    output$rank <- renderTable({
      r <- calc(); o <- order(r$total, decreasing = TRUE)
      data.frame(Rank = seq_along(o), Site = r$sites[o], `Weighted score` = r$total[o], check.names = FALSE)
    }, digits = 2)
    output$plot <- renderPlot({
      r <- calc()
      op <- par(mar = c(4, 9, 2.5, 1)); on.exit(par(op))
      o <- order(r$total)
      barplot(r$total[o], names.arg = r$sites[o], horiz = TRUE, las = 1, border = NA,
              col = ifelse(seq_along(o) == length(o), pp_col["orange"], pp_col["navy"]),
              main = "Weighted scores")
    })
  })
}
