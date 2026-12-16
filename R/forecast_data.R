# =============================================================================
# Topic: Forecasting data (upload Excel / CSV and select the series)
# Nahmias, Chapter 2 - Assignment 2
# Menu: Forecasting > Data
#
# The series chosen here is used by every page under Forecasting and Time Series.
# The server returns a reactive list(D, labels, name, freq).
#
# Needs: helpers.R
# =============================================================================


# -----------------------------------------------------------------------------
# 1) CALCULATIONS (helper functions, independent of the screen)
# -----------------------------------------------------------------------------

fc_examples <- list(
  "Aircraft engine failures (Ex. 2.2, quarterly)" =
    list(D = c(200, 250, 175, 186, 225, 285, 305, 190), freq = 4),
  "Seasonal demand (Ex. 2.7 / 2.8, quarterly)" =
    list(D = c(10, 20, 26, 17, 12, 23, 30, 22, 16, 33, 34, 26), freq = 4),
  "Airline passengers 1949-1960 (Box-Jenkins case, monthly)" =
    list(D = as.numeric(datasets::AirPassengers), freq = 12,
         labels = paste(month.abb, rep(1949:1960, each = 12))),
  "Linear trend (Figure 2-4)" =
    list(D = seq(2, 24, by = 2), freq = 4)
)


# -----------------------------------------------------------------------------
# 2) SCREEN (UI)
# -----------------------------------------------------------------------------

forecast_data_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(width = 3,
      h4("Data source"),
      radioButtons(ns("source"), NULL,
                   c("Example data" = "example", "Upload a file" = "upload")),
      conditionalPanel(sprintf("input['%s'] == 'example'", ns("source")),
        selectInput(ns("example"), "Example", names(fc_examples))),
      conditionalPanel(sprintf("input['%s'] == 'upload'", ns("source")),
        fileInput(ns("file"), "Excel (.xlsx/.xls) or CSV file",
                  accept = c(".csv", ".xlsx", ".xls")),
        helpText("One column per series. An optional column can hold the period names."),
        uiOutput(ns("col_select"))),
      hr(),
      numericInput(ns("freq"), "Season length N (used by seasonal methods)",
                   value = 4, min = 2, step = 1),
      helpText("This series is used by every module under Forecasting and Time Series.")
    ),
    mainPanel(width = 9,
      page_header("Forecasting data",
                  "Upload the demand history once; every forecasting method reads it from here."),
      uiOutput(ns("info")),
      plotOutput(ns("plot"), height = "320px"),
      DT::DTOutput(ns("table"))
    )
  )
}


# -----------------------------------------------------------------------------
# 3) CALCULATIONS (SERVER)
# -----------------------------------------------------------------------------

forecast_data_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    uploaded <- reactive({
      req(input$file)
      tryCatch(read_table_file(input$file$datapath, input$file$name),
               error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    })

    output$col_select <- renderUI({
      df <- uploaded(); req(df)
      num <- names(df)[vapply(df, function(x) is.numeric(x) ||
                                 all(!is.na(suppressWarnings(as.numeric(x[!is.na(x)])))),
                              logical(1))]
      tagList(
        selectInput(ns("series_col"), "Series (demand) column", num,
                    selected = if (length(num) > 1 && grepl("period|time|t$", tolower(num[1]))) num[2] else num[1]),
        selectInput(ns("label_col"), "Period name column", c("(none)", names(df)))
      )
    })

    observeEvent(input$example, {
      updateNumericInput(session, "freq", value = fc_examples[[input$example]]$freq)
    })

    data <- reactive({
      if (input$source == "example") {
        ex <- fc_examples[[input$example]]
        D <- ex$D
        labels <- if (!is.null(ex$labels)) ex$labels else as.character(seq_along(D))
        name <- input$example
      } else {
        df <- uploaded(); req(df, input$series_col)
        D <- parse_num(df[[input$series_col]])
        labels <- if (!is.null(input$label_col) && input$label_col != "(none)")
          as.character(df[[input$label_col]]) else as.character(seq_along(D))
        keep <- !is.na(D)
        D <- D[keep]; labels <- labels[keep]
        name <- input$series_col
      }
      list(D = D, labels = labels, name = name, freq = max(2, round(input$freq %||% 4)))
    })

    output$info <- renderUI({
      d <- data()
      summary_box(sprintf("Series: %s | %d observations | mean = %s | season length N = %d",
                          d$name, length(d$D), fmt(mean(d$D)), d$freq))
    })
    output$plot <- renderPlot({
      d <- data()
      op <- par(mar = c(4, 4.5, 2, 1)); on.exit(par(op))
      plot(seq_along(d$D), d$D, type = "b", pch = 19, col = pp_col["navy"], lwd = 2,
           xlab = "Period t", ylab = "Demand D_t", main = d$name, las = 1)
      grid(col = "grey85")
    })
    output$table <- DT::renderDT({
      d <- data()
      dt_show(data.frame(t = seq_along(d$D), Period = d$labels, Demand = d$D),
              pageLength = 12)
    })
    data
  })
}
