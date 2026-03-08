for (pkg in c("shiny", "quantmod", "ggplot2", "dplyr")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

library(shiny)
library(quantmod)
library(ggplot2)
library(dplyr)

STOCKS <- c("AAPL", "TSLA", "GOOG", "AMZN")

STOCK_COLORS <- c(
  AAPL = "#1f77b4",
  TSLA = "#d62728",
  GOOG = "#2ca02c",
  AMZN = "#ff7f0e"
)

ui <- fluidPage(

  tags$head(
    tags$style(HTML("
      body        { background-color: #f4f6f9; font-family: 'Segoe UI', sans-serif; }
      .navbar     { background-color: #1a1a2e !important; }
      .title-bar  { background: linear-gradient(90deg, #1a1a2e, #16213e);
                    color: white; padding: 20px 30px; margin-bottom: 20px;
                    border-radius: 0 0 10px 10px; }
      .title-bar h2 { margin: 0; font-size: 26px; font-weight: 700; letter-spacing: 1px; }
      .title-bar p  { margin: 4px 0 0; font-size: 13px; color: #adb5bd; }
      .sidebar-card { background: white; border-radius: 10px;
                      padding: 20px; box-shadow: 0 2px 10px rgba(0,0,0,.08); }
      .main-card    { background: white; border-radius: 10px;
                      padding: 25px; box-shadow: 0 2px 10px rgba(0,0,0,.08); }
      .metric-box   { background: #1a1a2e; color: white; border-radius: 8px;
                      padding: 14px 18px; margin-bottom: 12px; }
      .metric-box .ticker { font-size: 13px; color: #adb5bd; }
      .metric-box .value  { font-size: 22px; font-weight: 700; }
      .metric-box .pos    { color: #2ecc71; }
      .metric-box .neg    { color: #e74c3c; }
      hr { border-top: 1px solid #e0e0e0; }
    "))
  ),

  div(class = "title-bar",
    tags$h2("\U0001F4C8 Stock Market ROI Comparison Dashboard"),
    tags$p("Analyze Return on Investment across AAPL \u00B7 TSLA \u00B7 GOOG \u00B7 AMZN")
  ),

  fluidRow(

    column(3,
      div(class = "sidebar-card",
        tags$h5(tags$b("Controls"), style = "margin-top:0; color:#1a1a2e;"),
        hr(),

        checkboxGroupInput(
          inputId  = "selected_stocks",
          label    = "Select Stocks",
          choices  = STOCKS,
          selected = STOCKS
        ),
        hr(),

        dateRangeInput(
          inputId   = "date_range",
          label     = "Date Range",
          start     = Sys.Date() - 365,
          end       = Sys.Date(),
          min       = "2022-01-01",
          max       = Sys.Date(),
          format    = "yyyy-mm-dd",
          separator = " to "
        ),
        hr(),

        actionButton(
          inputId = "refresh",
          label   = "\u21BB Update Chart",
          class   = "btn btn-primary btn-block",
          style   = "background:#1a1a2e; border-color:#1a1a2e; width:100%;"
        ),

        br(),
        tags$small(style = "color:#888;",
          "Data downloaded live from Yahoo Finance via quantmod.")
      ),

      br(),

      div(class = "sidebar-card",
        tags$h5(tags$b("ROI Summary"), style = "margin-top:0; color:#1a1a2e;"),
        hr(),
        uiOutput("roi_cards")
      )
    ),

    column(9,
      div(class = "main-card",
        tags$h5(tags$b("ROI (%) Over Selected Period"),
                style = "margin-top:0; color:#1a1a2e;"),
        hr(),
        plotOutput("roi_plot", height = "460px"),
        br(),
        tags$small(style = "color:#888;",
          "ROI = ((Price - First Price) / First Price) \u00D7 100 %")
      )
    )
  )
)

server <- function(input, output, session) {

  roi_data <- eventReactive(input$refresh, {

    req(input$selected_stocks, input$date_range)

    tickers    <- input$selected_stocks
    start_date <- as.character(input$date_range[1])
    end_date   <- as.character(input$date_range[2])

    result_list <- list()

    withProgress(message = "Downloading stock data…", value = 0, {
      n <- length(tickers)
      for (i in seq_along(tickers)) {
        ticker <- tickers[i]
        incProgress(1 / n, detail = ticker)

        tryCatch({
          env <- new.env()
          getSymbols(
            Symbols     = ticker,
            src         = "yahoo",
            from        = start_date,
            to          = end_date,
            auto.assign = TRUE,
            env         = env
          )
          xts_obj <- env[[ticker]]

          df <- data.frame(
            Date   = index(xts_obj),
            Close  = as.numeric(Cl(xts_obj)),
            Ticker = ticker,
            stringsAsFactors = FALSE
          )

          df <- df[!is.na(df$Close), ]

          first_price <- df$Close[1]
          df$ROI      <- ((df$Close - first_price) / first_price) * 100

          result_list[[ticker]] <- df

        }, error = function(e) {
          showNotification(
            paste("Failed to download", ticker, ":", conditionMessage(e)),
            type = "error", duration = 6
          )
        })
      }
    })

    if (length(result_list) == 0) return(NULL)
    bind_rows(result_list)

  }, ignoreNULL = FALSE)

  observe({
    isolate(input$refresh)
  })

  shiny::isolate({
    shiny::invalidateLater(100)
  })

  output$roi_plot <- renderPlot({

    df <- roi_data()

    validate(
      need(!is.null(df) && nrow(df) > 0,
           "No data available. Click 'Update Chart' or adjust the date range.")
    )

    ggplot(df, aes(x = Date, y = ROI, color = Ticker)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "grey60", linewidth = 0.6) +
      geom_line(linewidth = 1.1, alpha = 0.9) +
      scale_color_manual(values = STOCK_COLORS) +
      scale_x_date(date_labels = "%b %Y", date_breaks = "2 months") +
      scale_y_continuous(labels = function(x) paste0(x, "%")) +
      labs(
        title   = paste("ROI Comparison:", paste(unique(df$Ticker), collapse = ", ")),
        x       = "Date",
        y       = "Return on Investment (%)",
        color   = "Stock",
        caption = "Source: Yahoo Finance via quantmod"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title       = element_text(face = "bold", size = 16, color = "#1a1a2e"),
        axis.text.x      = element_text(angle = 45, hjust = 1),
        panel.grid.minor = element_blank(),
        legend.position  = "top",
        legend.title     = element_text(face = "bold")
      )
  })

  output$roi_cards <- renderUI({

    df <- roi_data()
    if (is.null(df) || nrow(df) == 0) {
      return(tags$p("No data yet. Click 'Update Chart'.",
                    style = "color:#888; font-size:13px;"))
    }

    summary_df <- df %>%
      group_by(Ticker) %>%
      summarise(final_roi = last(ROI), .groups = "drop") %>%
      arrange(desc(final_roi))

    cards <- lapply(seq_len(nrow(summary_df)), function(i) {
      ticker    <- summary_df$Ticker[i]
      roi_val   <- summary_df$final_roi[i]
      direction <- if (roi_val >= 0) "pos" else "neg"
      arrow     <- if (roi_val >= 0) "\u25B2" else "\u25BC"

      div(class = "metric-box",
        div(class = "ticker", ticker),
        div(class = paste("value", direction),
            paste0(arrow, " ", sprintf("%.2f", roi_val), "%"))
      )
    })

    do.call(tagList, cards)
  })

  observe({
    shinyjs_loaded <- requireNamespace("shinyjs", quietly = TRUE)
  })

  session$onFlush(function() {
    isolate(shiny::updateActionButton(session, "refresh"))
  }, once = TRUE)
}

shinyApp(ui = ui, server = server)
