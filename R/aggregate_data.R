# =============================================================================
# Topic: Aggregate planning data, costs and productivity
# Nahmias, Chapter 3 - Assignment 3
# Menu: Aggregate Planning > Data, costs and productivity
#
# K = units produced / (workers x working days)
# Units per worker in period t = K n_t; net demand: D_1 - I_0 and D_T + I_T
# The server returns a reactive list used by every Aggregate Planning page.
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

ap_example_data <- data.frame(Period = month.abb[1:6],
                              Demand = c(1280, 640, 900, 1200, 2000, 1400),
                              `Working days` = c(20, 24, 18, 26, 22, 15),
                              check.names = FALSE)


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

aggregate_data_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 4,
      h4("Productivity"),
      radioButtons(ns("kmode"), NULL, c("Compute K from past data" = "past", "Enter K directly" = "direct"),
                   inline = TRUE),
      conditionalPanel(sprintf("input['%s'] == 'past'", ns("kmode")),
        fluidRow(column(4, numericInput(ns("units"), "Units produced", 245, min = 0)),
                 column(4, numericInput(ns("workers"), "Workers", 76, min = 1)),
                 column(4, numericInput(ns("days"), "Working days", 22, min = 1)))),
      conditionalPanel(sprintf("input['%s'] == 'direct'", ns("kmode")),
        numericInput(ns("K"), "K (units per worker per day)", 0.14653, min = 0, step = 0.001)),
      uiOutput(ns("ktext")),
      checkboxInput(ns("round3"), "Round K n_t to 3 decimals (as in Nahmias)", TRUE),
      h4("Start and end"),
      fluidRow(column(4, numericInput(ns("W0"), "W0 (workers)", 300, min = 0)),
               column(4, numericInput(ns("I0"), "I0 (start inv.)", 500, min = 0)),
               column(4, numericInput(ns("IT"), "I_T (end inv.)", 600, min = 0))),
      h4("Costs ($)"),
      fluidRow(column(4, numericInput(ns("cH"), "Hire c_H", 500, min = 0)),
               column(4, numericInput(ns("cF"), "Fire c_F", 1000, min = 0)),
               column(4, numericInput(ns("cI"), "Hold c_I", 80, min = 0))),
      fluidRow(column(4, numericInput(ns("cR"), "Regular c_R", 0, min = 0)),
               column(4, numericInput(ns("cO"), "Overtime c_O", 0, min = 0)),
               column(4, numericInput(ns("cU"), "Idle c_U", 0, min = 0))),
      fluidRow(column(6, numericInput(ns("cS"), "Subcontract c_S", 0, min = 0))),
      helpText("c_I is per unit per period, charged on ending inventory. Overtime units cost c_R + c_O.")
    ),
    mainPanel(width = 8,
      page_header("Aggregate planning data",
                  "Upload or edit the period names, demand forecasts and working days (example: Densepack, Example 3.2)."),
      edit_table_ui(ns("tbl"), note = "Double-click a cell to edit; click outside the cell (or press Tab) to save. Upload a file with the columns Period, Demand, Working days."),
      uiOutput(ns("check")),
      h4("Units per worker and net demand (Table 3-1)"),
      DT::DTOutput(ns("summary")),
      plotOutput(ns("plot"), height = "300px")
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

aggregate_data_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    tbl <- edit_table_server("tbl", ap_example_data)

    K <- reactive({
      if (input$kmode == "past") {
        validate(need(ok_nonneg(input$units) && isTRUE(input$workers > 0) && isTRUE(input$days > 0),
                      "Enter positive past data for K."))
        input$units / (input$workers * input$days)
      } else {
        validate(need(isTRUE(input$K > 0), "K must be positive."))
        input$K
      }
    })
    output$ktext <- renderUI({
      if (input$kmode == "past")
        helpText(sprintf("K = %s / (%s x %s) = %s units per worker per day",
                         input$units, input$workers, input$days, fmt(K(), 5)))
    })

    data <- reactive({
      df <- tbl()
      validate(need(ncol(df) >= 3, "The table needs the columns Period, Demand and Working days."))
      D <- parse_num(df[[2]]); n <- parse_num(df[[3]])
      validate(need(all(!is.na(D)) && all(D >= 0), "Demand values must be non-negative numbers."),
               need(all(!is.na(n)) && all(n > 0), "Working days must be positive numbers."),
               need(ok_nonneg(input$W0, input$I0, input$IT, input$cH, input$cF, input$cI,
                              input$cR, input$cO, input$cU, input$cS),
                    "Costs and start/end values must be non-negative."))
      Kn <- K() * n
      if (isTRUE(input$round3)) Kn <- round(Kn, 3)
      list(periods = as.character(df[[1]]), D = D, n = n, K = K(), Kn = Kn,
           W0 = input$W0, I0 = input$I0, IT = input$IT,
           cH = input$cH, cF = input$cF, cI = input$cI, cR = input$cR,
           cO = input$cO, cU = input$cU, cS = input$cS)
    })

    output$check <- renderUI({
      d <- data()
      summary_box(sprintf("K = %s units per worker per day | Periods: %d | Total demand: %s | Total net demand: %s",
                          fmt(d$K, 5), length(d$D), fmt(sum(d$D), 0), fmt(sum(ap_net_demand(d)), 0)))
    })
    output$summary <- DT::renderDT({
      d <- data(); nd <- ap_net_demand(d)
      dt_show(data.frame(Period = d$periods, `Working days` = d$n, Demand = d$D,
                         `Units per worker (K n_t)` = d$Kn, `Net demand` = nd,
                         `Cum. net demand` = cumsum(nd),
                         `Min. workers` = ceiling(pmax(nd, 0) / d$Kn - 1e-9),
                         check.names = FALSE), digits = 3)
    })
    output$plot <- renderPlot({
      d <- data(); nd <- ap_net_demand(d); T <- length(nd)
      op <- par(mar = c(4, 4.5, 2.5, 1)); on.exit(par(op))
      b <- barplot(nd, names.arg = d$periods, col = pp_col["teal"], border = NA, las = 1,
                   ylim = c(0, max(cumsum(nd)) * 1.1), main = "Net demand (bars) and cumulative net demand (line)",
                   ylab = "Units")
      lines(b, cumsum(nd), type = "b", pch = 19, lwd = 2, col = pp_col["navy"])
    })
    data
  })
}
