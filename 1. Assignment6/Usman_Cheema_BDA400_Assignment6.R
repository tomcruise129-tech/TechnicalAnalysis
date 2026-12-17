# Usman Cheema | BDA400 | Assignment 6
# Technical Analysis using R - Visualization Phase

library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)

ui <- fluidPage(
  titlePanel("Stock Portfolio Dashboard"),
  sidebarLayout(
    sidebarPanel(
      textInput("symbol", "Stock Symbol:", value = "AAPL"),
      dateRangeInput(
        "date_range", "Select Date Range:",
        start = Sys.Date() - 365, end = Sys.Date()
      ),
      selectInput(
        "time_frame", "Select Time Frame:",
        choices = c("Daily", "Weekly", "Monthly")
      ),
      selectInput(
        "chart_type", "Select Chart Type:",
        choices = c("Line", "Area", "Candlestick")
      ),
      checkboxGroupInput(
        "technical_indicators", "Show Technical Indicators:",
        choices = c("Moving Averages", "RSI", "MACD"),
        selected = c("Moving Averages", "RSI", "MACD")
      )
    ),
    mainPanel(
      h4("Stock Price and Trading Signals"),
      plotOutput("stock_chart", height = "400px"),
      h4("RSI"),
      plotOutput("rsi_chart", height = "220px"),
      h4("MACD"),
      plotOutput("macd_chart", height = "220px")
    )
  )
)

server <- function(input, output, session) {

  # Download stock prices from Yahoo Finance.
  stock_data <- reactive({
    req(input$symbol, input$date_range)

    tryCatch({
      raw_data <- getSymbols(
        input$symbol,
        src = "yahoo",
        from = as.Date(input$date_range[1]),
        to = as.Date(input$date_range[2]) + 1,
        auto.assign = FALSE
      )

      # Change daily data to weekly or monthly data when selected.
      if (input$time_frame == "Weekly") {
        raw_data <- to.weekly(raw_data, indexAt = "lastof", OHLC = TRUE)
      } else if (input$time_frame == "Monthly") {
        raw_data <- to.monthly(raw_data, indexAt = "lastof", OHLC = TRUE)
      }

      data.frame(
        Date = as.Date(index(raw_data)),
        Open = as.numeric(Op(raw_data)),
        High = as.numeric(Hi(raw_data)),
        Low = as.numeric(Lo(raw_data)),
        Close = as.numeric(Cl(raw_data)),
        Volume = as.numeric(Vo(raw_data))
      )
    }, error = function(e) {
      validate(need(
        FALSE,
        paste("Could not download data. Check the stock symbol and dates.", e$message)
      ))
    })
  })

  # Calculate moving averages, RSI, MACD and trading signals.
  indicator_data <- reactive({
    data <- stock_data()
    validate(need(nrow(data) > 1, "Not enough stock data for this date range."))

    data$SMA20 <- as.numeric(TTR::SMA(data$Close, n = 20))
    data$SMA50 <- as.numeric(TTR::SMA(data$Close, n = 50))
    data$RSI <- as.numeric(TTR::RSI(data$Close, n = 14))

    macd_result <- TTR::MACD(data$Close, nFast = 12, nSlow = 26, nSig = 9)
    data$MACD <- as.numeric(macd_result[, 1])
    data$SignalLine <- as.numeric(macd_result[, 2])

    # Buy when SMA20 crosses above SMA50.
    # Sell when SMA20 crosses below SMA50.
    # Otherwise, the signal is Hold.
    data$Signal <- "Hold"

    if (nrow(data) > 1) {
      previous_short <- c(NA, data$SMA20[-nrow(data)])
      previous_long <- c(NA, data$SMA50[-nrow(data)])

      buy_points <- which(
        data$SMA20 > data$SMA50 & previous_short <= previous_long
      )
      sell_points <- which(
        data$SMA20 < data$SMA50 & previous_short >= previous_long
      )

      buy_points <- buy_points[!is.na(buy_points)]
      sell_points <- sell_points[!is.na(sell_points)]

      if (length(buy_points) > 0) data$Signal[buy_points] <- "Buy"
      if (length(sell_points) > 0) data$Signal[sell_points] <- "Sell"
    }

    data
  })

  # Display the stock price chart and moving averages.
  output$stock_chart <- renderPlot({
    data <- indicator_data()
    p <- ggplot(data, aes(x = Date))

    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close), linewidth = 0.6)
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(aes(y = Close), alpha = 0.35)
    } else {
      p <- p +
        geom_segment(aes(xend = Date, y = Low, yend = High)) +
        geom_rect(
          aes(
            xmin = Date - 0.3,
            xmax = Date + 0.3,
            ymin = pmin(Open, Close),
            ymax = pmax(Open, Close),
            fill = Close >= Open
          )
        ) +
        scale_fill_manual(values = c("TRUE" = "white", "FALSE" = "grey"))
    }

    # The checkbox turns the moving average lines on and off.
    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p +
        geom_line(aes(y = SMA20), na.rm = TRUE, linewidth = 0.6) +
        geom_line(aes(y = SMA50), na.rm = TRUE, linewidth = 0.6, linetype = "dashed")
    }

    # Show labels only for Buy and Sell signals.
    signal_points <- data[data$Signal != "Hold" & !is.na(data$Signal), ]
    if (nrow(signal_points) > 0) {
      p <- p +
        geom_text(
          data = signal_points,
          aes(y = Close, label = Signal),
          vjust = -0.8,
          size = 3
        )
    }

    p +
      labs(
        title = paste(input$symbol, "Stock Price"),
        x = "Date",
        y = "Price (USD)"
      ) +
      theme_minimal()
  })

  # Display RSI when it is selected.
  output$rsi_chart <- renderPlot({
    req("RSI" %in% input$technical_indicators)
    data <- indicator_data()

    ggplot(data, aes(x = Date, y = RSI)) +
      geom_line() +
      geom_hline(yintercept = 70, linetype = "dashed") +
      geom_hline(yintercept = 30, linetype = "dashed") +
      labs(x = "Date", y = "RSI") +
      theme_minimal()
  })

  # Display MACD when it is selected.
  output$macd_chart <- renderPlot({
    req("MACD" %in% input$technical_indicators)
    data <- indicator_data()

    ggplot(data, aes(x = Date)) +
      geom_line(aes(y = MACD)) +
      geom_line(aes(y = SignalLine), linetype = "dashed") +
      labs(x = "Date", y = "MACD") +
      theme_minimal()
  })
}

shinyApp(ui = ui, server = server)
