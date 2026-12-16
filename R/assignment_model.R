# =============================================================================
# Topic: Assignment model - Hungarian method
# Chapter 10 Facility Layout (Example 10.3) - Assignment 4
# Menu: Facility Layout > Assignment model
#
# 1. Subtract row minima  2. Subtract column minima  3. Assign zeros
# 4. Cover zeros with the fewest lines  5. Adjust by the smallest uncovered number
# M = not allowed; dummy machines with zero cost when there are more locations
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

# Hungarian method with a log of every step
# maximum matching on zero cells (augmenting paths)
.zero_matching <- function(Z) {
  n <- nrow(Z); match_col <- rep(NA_integer_, ncol(Z))
  try_row <- function(i, seen) {
    for (j in which(Z[i, ])) {
      if (seen[j]) next
      seen[j] <- TRUE
      if (is.na(match_col[j])) { match_col[j] <<- i; return(list(ok = TRUE, seen = seen)) }
      r <- try_row(match_col[j], seen); seen <- r$seen
      if (r$ok) { match_col[j] <<- i; return(list(ok = TRUE, seen = seen)) }
    }
    list(ok = FALSE, seen = seen)
  }
  for (i in 1:n) try_row(i, rep(FALSE, ncol(Z)))
  match_col
}

# minimum number of lines covering all zeros (Konig's theorem)
.min_cover <- function(Z, match_col) {
  n <- nrow(Z); match_row <- rep(NA_integer_, n)
  for (j in seq_along(match_col)) if (!is.na(match_col[j])) match_row[match_col[j]] <- j
  vis_r <- is.na(match_row); vis_c <- rep(FALSE, ncol(Z))
  queue <- which(vis_r)
  while (length(queue) > 0) {
    i <- queue[1]; queue <- queue[-1]
    for (j in which(Z[i, ] & !vis_c)) {
      vis_c[j] <- TRUE
      r <- match_col[j]
      if (!is.na(r) && !vis_r[r]) { vis_r[r] <- TRUE; queue <- c(queue, r) }
    }
  }
  list(rows = which(!vis_r), cols = which(vis_c))
}

hungarian <- function(C, max_iter = 100) {
  n <- nrow(C); steps <- list()
  A <- C
  A <- A - apply(A, 1, min)
  steps[[length(steps) + 1]] <- list(title = "Step 1: subtract the smallest number of each row", M = A)
  A <- t(t(A) - apply(A, 2, min))
  steps[[length(steps) + 1]] <- list(title = "Step 2: subtract the smallest number of each column", M = A)
  for (it in 1:max_iter) {
    Z <- abs(A) < 1e-9
    mc <- .zero_matching(Z)
    if (sum(!is.na(mc)) == n) {
      assign <- integer(n); for (j in seq_along(mc)) assign[mc[j]] <- j
      steps[[length(steps) + 1]] <- list(title = sprintf("Step 3: %d independent zeros -> optimal assignment", n),
                                         M = A, assign = assign)
      return(list(assign = assign, cost = sum(C[cbind(1:n, assign)]), steps = steps))
    }
    cv <- .min_cover(Z, mc)
    nlines <- length(cv$rows) + length(cv$cols)
    unc <- A[setdiff(1:n, cv$rows), setdiff(1:ncol(A), cv$cols), drop = FALSE]
    k <- min(unc)
    steps[[length(steps) + 1]] <- list(
      title = sprintf("Step 4: only %d zeros can be assigned; %d lines cover all zeros (rows: %s; columns: %s)",
                      sum(!is.na(mc)), nlines,
                      if (length(cv$rows)) paste(cv$rows, collapse = ", ") else "-",
                      if (length(cv$cols)) paste(cv$cols, collapse = ", ") else "-"),
      M = A, rows = cv$rows, cols = cv$cols)
    A[setdiff(1:n, cv$rows), setdiff(1:ncol(A), cv$cols)] <-
      A[setdiff(1:n, cv$rows), setdiff(1:ncol(A), cv$cols)] - k
    A[cv$rows, cv$cols] <- A[cv$rows, cv$cols] + k
    steps[[length(steps) + 1]] <- list(
      title = sprintf("Step 5: smallest uncovered number = %s; subtract it from uncovered cells, add it where lines cross",
                      format(round(k, 4))), M = A)
  }
  stop("Hungarian method did not converge")
}

fl_assign_example <- data.frame(`Machine \\ Location` = c("1 Punch press", "2 Grinder", "3 Lathe", "4 Welder"),
                                A = c("94", "62", "75", "11"), B = c("13", "19", "88", "M"),
                                C = c("62", "84", "18", "81"), D = c("71", "96", "80", "21"),
                                check.names = FALSE)


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

assignment_model_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      helpText("Rows = machines, columns = locations. Type M for a pair that is not allowed."),
      numericInput(ns("M"), "Value used for M", 1e6, min = 1),
      radioButtons(ns("obj"), "Objective", c("Minimize cost" = "min", "Maximize (profit)" = "max"), inline = TRUE),
      helpText("More locations than machines: dummy machines with zero cost are added; their locations stay empty.")
    ),
    mainPanel(width = 9,
      page_header("Assignment model - Hungarian method", "Assign machines to locations when costs do not interact (Example 10.3, Melder Inc.)."),
      edit_table_ui(ns("tbl"), cols = TRUE, note = "Double-click a cell to edit; click outside the cell (or press Tab) to save. Add columns for more locations."),
      uiOutput(ns("result")),
      DT::DTOutput(ns("assign_tab")),
      h4("Steps of the Hungarian method"),
      uiOutput(ns("steps"))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

assignment_model_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    tbl <- edit_table_server("tbl", fl_assign_example, col_prefix = "Location")
    calc <- reactive({
      df <- tbl()
      C <- table_to_matrix(df, M = input$M)
      validate(need(nrow(C) >= 1 && ncol(C) >= 1, "Enter a cost matrix."))
      rn <- rownames(C); cn <- colnames(C)
      note <- NULL
      if (ncol(C) > nrow(C)) {
        k <- ncol(C) - nrow(C)
        C <- rbind(C, matrix(0, k, ncol(C))); rn <- c(rn, paste("Dummy", 1:k))
        note <- sprintf("%d dummy machine(s) added.", k)
      } else if (nrow(C) > ncol(C)) {
        k <- nrow(C) - ncol(C)
        C <- cbind(C, matrix(0, nrow(C), k)); cn <- c(cn, paste("Dummy loc.", 1:k))
        note <- sprintf("More machines than locations: %d dummy location(s) added; machines assigned to them are not placed.", k)
      }
      work <- if (input$obj == "max") { big <- max(C[C < input$M]); ifelse(C >= input$M, input$M, big - C) } else C
      h <- hungarian(work)
      list(C = C, rn = rn, cn = cn, h = h, note = note,
           cost = sum(C[cbind(seq_len(nrow(C)), h$assign)]))
    })
    output$result <- renderUI({
      r <- calc()
      bad <- any(r$C[cbind(seq_len(nrow(r$C)), r$h$assign)] >= input$M)
      tagList(summary_box(sprintf("Optimal total %s = %s. %s", ifelse(input$obj == "max", "profit", "cost"),
                                  fmt(r$cost), r$note %||% "")),
              if (bad) div(class = "alert alert-warning", "The solution uses an M cell: there is no feasible assignment."))
    })
    output$assign_tab <- DT::renderDT({
      r <- calc(); a <- r$h$assign
      dt_show(data.frame(Machine = r$rn, Location = r$cn[a], Cost = r$C[cbind(seq_along(a), a)]), 2)
    })
    output$steps <- renderUI({
      r <- calc()
      tagList(
        h5("Step 0: the starting cost matrix"),
        html_matrix(r$C, r$rn, r$cn, M_big = input$M),
        lapply(r$h$steps, function(s) tagList(
          h5(s$title),
          html_matrix(s$M, r$rn, r$cn, cover_r = s$rows %||% integer(0), cover_c = s$cols %||% integer(0),
                      assign = s$assign, M_big = input$M / 2)))
      )
    })
  })
}
