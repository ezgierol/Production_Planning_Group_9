# =============================================================================
# Topic: ABC analysis, item list and policy table
# Nahmias, Chapter 5 - Assignment 5
# Menu: Inventory Planning > ABC analysis
#
# Annual $ volume = annual demand x unit cost; sort, cumulative %, classes A / B / C
# Policy table: EOQ and reorder point for every item; download as Excel or CSV
# The server returns the item list, used by eoq.R and epq.R
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

inv_item_cols <- c("Item", "Annual demand", "Unit cost", "Setup cost", "Holding rate", "Lead time (days)")

abc_analysis <- function(item, demand, cost, A = 80, B = 95) {
  vol <- demand * cost
  o <- order(vol, decreasing = TRUE)
  cum <- cumsum(vol[o]) / sum(vol) * 100
  prev <- c(0, head(cum, -1))
  # an item gets the class of the band in which its cumulative % starts
  cls <- ifelse(prev < A - 1e-9, "A", ifelse(prev < B - 1e-9, "B", "C"))
  data.frame(Rank = seq_along(o), Item = item[o], `Annual demand` = demand[o], `Unit cost` = cost[o],
             `Annual $ volume` = vol[o], `% of $ volume` = vol[o] / sum(vol) * 100,
             `Cumulative %` = cum, `% of items` = seq_along(o) / length(o) * 100,
             Class = cls, check.names = FALSE)
}


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

abc_analysis_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      h5("Item list"),
      helpText("Upload a file (one row per item) or type the items on the right. Item, annual demand and unit cost are needed; the other columns are only used by the policy table."),
      uiOutput(ns("cols")),
      h5("Class limits (% of $ volume)"),
      fluidRow(column(6, numericInput(ns("A"), "A up to", 80, min = 1, max = 100)),
               column(6, numericInput(ns("B"), "B up to", 95, min = 1, max = 100))),
      hr(),
      h5("Policy table settings"),
      selectInput(ns("l_unit"), "Lead time column is in", time_units, selected = "day"),
      numericInput(ns("wd"), "Working days per year", NA, min = 1),
      numericInput(ns("K_def"), "Setup cost if no column", NA, min = 0),
      numericInput(ns("I_def"), "Holding rate I if no column", NA, min = 0, step = 0.01),
      numericInput(ns("L_def"), "Lead time if no column", NA, min = 0)
    ),
    mainPanel(width = 9,
      page_header("ABC analysis", "Rank the items by annual $ volume and classify them (Pareto principle)."),
      tabsetPanel(
        tabPanel("Item data", edit_table_ui(ns("items"), note = "Annual demand is per year. Double-click a cell to edit; click outside the cell (or press Tab) to save.")),
        tabPanel("ABC result", uiOutput(ns("summary")),
                 fluidRow(column(5, tableOutput(ns("classes"))), column(7, plotOutput(ns("pareto"), height = "340px"))),
                 DT::DTOutput(ns("abc")), dl_buttons(ns, "abc")),
        tabPanel("Policy table (EOQ for all items)",
                 helpText("Q* = sqrt(2 K lambda / (I c)), R = lambda x lead time (orders on the way are subtracted); quantities rounded up."),
                 DT::DTOutput(ns("policy")), dl_buttons(ns, "policy"))
      )
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

abc_analysis_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    items <- edit_table_server("items", empty_table(inv_item_cols))
    output$cols <- renderUI({
      nm <- names(items()); pick <- function(p, d) { k <- grep(p, nm, ignore.case = TRUE); if (length(k)) nm[k[1]] else d }
      opt <- c("(none)", nm)
      tagList(
        selectInput(ns("c_item"), "Item code column", nm, pick("item|code|name", nm[1])),
        selectInput(ns("c_dem"), "Annual demand column", nm, pick("demand|usage", nm[min(2, length(nm))])),
        selectInput(ns("c_cost"), "Unit cost column", nm, pick("unit cost|cost|price", nm[min(3, length(nm))])),
        selectInput(ns("c_K"), "Setup cost column (optional)", opt, pick("setup|order", "(none)")),
        selectInput(ns("c_I"), "Holding rate column (optional)", opt, pick("holding|rate|interest", "(none)")),
        selectInput(ns("c_L"), "Lead time column (optional)", opt, pick("lead", "(none)")))
    })
    clean <- reactive({
      df <- items(); nm <- names(df)
      validate(need(!table_is_empty(df), "Please upload or enter data."),
               need(ncol(df) >= 3, "The item list needs at least the columns item, annual demand and unit cost."))
      guess <- function(p, d) { k <- grep(p, nm, ignore.case = TRUE); if (length(k)) nm[k[1]] else d }
      # the column choices exist only after the page has been opened; until then use the best guess
      c_item <- input$c_item %||% guess("item|code|name", nm[1])
      c_dem <- input$c_dem %||% guess("demand|usage", nm[min(2, length(nm))])
      c_cost <- input$c_cost %||% guess("unit cost|cost|price", nm[min(3, length(nm))])
      c_K <- input$c_K %||% guess("setup|order", "(none)")
      c_I <- input$c_I %||% guess("holding|rate|interest", "(none)")
      c_L <- input$c_L %||% guess("lead", "(none)")
      req(all(c(c_item, c_dem, c_cost) %in% nm))
      validate_table(df, c(c_item, c_dem, c_cost))
      d <- parse_num(df[[c_dem]]); c <- parse_num(df[[c_cost]])
      validate(need(all(d >= 0) && all(c >= 0), "Demand and unit cost cannot be negative."))
      col_or <- function(col, def) if (is.null(col) || col == "(none)" || !(col %in% names(df))) rep(def, nrow(df)) else parse_num(df[[col]])
      data.frame(Item = as.character(df[[c_item]]), Demand = d, Cost = c,
                 K = col_or(c_K, input$K_def), I = col_or(c_I, input$I_def),
                 L = col_or(c_L, input$L_def), stringsAsFactors = FALSE)
    })
    abc <- reactive({
      x <- clean()
      validate(need(isTRUE(input$A > 0 && input$B > input$A && input$B <= 100),
                    "Class limits must satisfy 0 < A < B <= 100."))
      abc_analysis(x$Item, x$Demand, x$Cost, input$A, input$B)
    })
    output$summary <- renderUI({
      a <- abc(); tot <- sum(a$`Annual $ volume`)
      s <- sapply(c("A", "B", "C"), function(k) sprintf("%s: %d items (%s%% of items, %s%% of $)", k, sum(a$Class == k),
                                                        fmt(100 * mean(a$Class == k), 0), fmt(100 * sum(a$`Annual $ volume`[a$Class == k]) / tot, 1)))
      summary_box(paste0("Total annual $ volume = ", fmt_money(tot, 0), ". ", paste(s, collapse = "; "), "."))
    })
    output$classes <- renderTable({
      a <- abc(); tot <- sum(a$`Annual $ volume`)
      do.call(rbind, lapply(c("A", "B", "C"), function(k) data.frame(Class = k, Items = sum(a$Class == k),
        `$ volume` = fmt(sum(a$`Annual $ volume`[a$Class == k]), 0),
        `% of $` = fmt(100 * sum(a$`Annual $ volume`[a$Class == k]) / tot, 1), check.names = FALSE)))
    })
    output$pareto <- renderPlot({
      a <- abc()
      cols <- c(A = unname(pp_col["red"]), B = unname(pp_col["orange"]), C = unname(pp_col["teal"]))
      op <- par(mar = c(5, 4.5, 2.5, 4.5)); on.exit(par(op))
      b <- barplot(a$`% of $ volume`, names.arg = a$Item, col = cols[a$Class], border = NA, las = 2,
                   ylim = c(0, 100), ylab = "% of annual $ volume", main = "Pareto chart", cex.names = 0.75)
      lines(b, a$`Cumulative %`, type = "b", pch = 19, lwd = 2, col = pp_col["navy"])
      axis(4, las = 1); mtext("Cumulative %", 4, line = 3)
      abline(h = c(input$A, input$B), lty = 2, col = pp_col["grey"])
      legend("right", bty = "n", fill = cols, border = NA, legend = paste("Class", names(cols)))
    })
    output$abc <- DT::renderDT({
      tb <- dt_show(abc(), 2, pageLength = 20)
      DT::formatStyle(tb, "Class", backgroundColor = DT::styleEqual(c("A", "B", "C"), c("#f5b7b1", "#fad7a0", "#a3e4d7")))
    })
    policy <- reactive({
      x <- clean(); a <- abc()
      miss <- c(`setup cost` = anyNA(x$K), `holding rate` = anyNA(x$I), `lead time` = anyNA(x$L))
      validate(need(!any(miss), sprintf("For the policy table, fill in the %s (in the item list, or choose (none) for the column and enter one value in the sidebar). Empty cells are not counted as 0.",
                                        paste(names(miss)[miss], collapse = ", "))))
      if (input$l_unit == "day") validate_inputs(list(`Working days per year` = input$wd))
      L_years <- x$L / per_year(input$l_unit, input$wd)
      rows <- lapply(seq_len(nrow(x)), function(i) {
        h <- x$I[i] * x$Cost[i]
        if (is.na(h) || h <= 0 || is.na(x$K[i]) || x$Demand[i] <= 0) return(NULL)
        p <- eoq_policy(x$K[i], x$Demand[i], h, L_years[i])
        data.frame(Item = x$Item[i], Class = a$Class[match(x$Item[i], a$Item)],
                   `Annual demand` = x$Demand[i], `Q*` = p$Q, `Order quantity Q` = p$Qr,
                   `Orders per year` = p$Nr, `Weeks between orders` = p$Tr * 52,
                   `Reorder point R` = p$Rr, `Orders on the way` = p$n_way,
                   `Annual ordering + holding cost` = sum(p$cost_r[1:2]), check.names = FALSE)
      })
      do.call(rbind, rows)
    })
    output$policy <- DT::renderDT(dt_show(policy(), 2, pageLength = 20))
    dl_handlers(output, "abc", abc, "abc_analysis")
    dl_handlers(output, "policy", policy, "inventory_policy_table")
  })
}
