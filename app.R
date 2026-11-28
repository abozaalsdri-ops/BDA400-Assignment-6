library(shiny)
library(ggplot2)
library(quantmod)

stock_data <- getSymbols(
  "AAPL",
  src = "yahoo",
  from = "2023-01-01",
  to = "2023-07-01",
  auto.assign = FALSE
)

ui <- fluidPage(
  titlePanel("Apple Stock Dashboard"),
  dateRangeInput(
    "dates", "Select date range",
    start = "2023-01-01", end = "2023-06-30",
    min = "2023-01-01", max = "2023-06-30"
  ),
  selectInput(
    "period", "Time frame",
    choices = c("Daily", "Weekly", "Monthly")
  ),  selectInput(
    "chart_type", "Chart type",
    choices = c("Line", "Area", "Candlestick")
  ),  checkboxInput("show_ma", "Show moving averages (20 and 50)", FALSE),
  checkboxInput("show_momentum", "Show RSI and MACD", FALSE),
  plotOutput("stock_chart"),
  conditionalPanel(
    condition = "input.show_momentum",
    plotOutput("momentum_chart")
  )
) 

server <- function(input, output) {
  output$momentum_chart <- renderPlot({
    req(input$show_momentum, input$dates, input$period)
    
    selected <- stock_data[paste(input$dates, collapse = "/")]
    validate(need(NROW(selected) > 0, "No trading data in this date range."))
    
    if (input$period == "Weekly") {
      selected <- xts::to.weekly(selected, indexAt = "endof")
    }
    if (input$period == "Monthly") {
      selected <- xts::to.monthly(selected, indexAt = "endof")
    }
    
    close <- as.numeric(Cl(selected))
    dates <- as.Date(zoo::index(selected))
    validate(need(length(close) >= 34, "Choose Daily or a longer date range."))
    
    rsi <- TTR::RSI(close, n = 14)
    macd <- TTR::MACD(close, percent = FALSE)
    
    par(mfrow = c(2, 1), mar = c(3, 4, 2, 1))
    plot(dates, rsi, type = "l", ylim = c(0, 100),
         col = "purple", main = "RSI (14)", xlab = "", ylab = "RSI")
    abline(h = c(30, 70), lty = 2, col = "gray")
    
    plot(dates, macd[, "macd"], type = "l", col = "blue",
         ylim = range(macd, na.rm = TRUE),
         main = "MACD", xlab = "", ylab = "MACD")
    lines(dates, macd[, "signal"], col = "orange")
    legend("topleft", c("MACD", "Signal"),
           col = c("blue", "orange"), lty = 1, bty = "n")
  })
  output$stock_chart <- renderPlot({
    req(input$dates, input$period)
    
    # Keep prices within the selected dates.
    selected <- stock_data[paste(input$dates, collapse = "/")]
    validate(need(NROW(selected) > 0, "No trading data in this date range."))
    
    if (input$period == "Weekly") {
      selected <- xts::to.weekly(selected, indexAt = "endof")
    }
    if (input$period == "Monthly") {
      selected <- xts::to.monthly(selected, indexAt = "endof")
    }
    
    prices <- data.frame(
      Date = as.Date(zoo::index(selected)),
      Open = as.numeric(Op(selected)),
      High = as.numeric(Hi(selected)),
      Low = as.numeric(Lo(selected)),
      Close = as.numeric(Cl(selected))
    )
    prices$Direction <- ifelse(prices$Close >= prices$Open, "Up", "Down")
    
    chart <- ggplot(prices, aes(Date, Close))
    
    chart <- switch(
      input$chart_type,
      Line = chart + geom_line(color = "steelblue") +
        geom_point(color = "steelblue", size = 1.5),
      Area = chart + geom_area(fill = "steelblue", alpha = 0.5),
      Candlestick = chart +
        geom_linerange(aes(ymin = Low, ymax = High, color = Direction)) +
        geom_segment(
          aes(xend = Date, y = Open, yend = Close, color = Direction),
          linewidth = 3
        ) +
        scale_color_manual(values = c(Up = "darkgreen", Down = "firebrick"))
    )   
    if (isTRUE(input$show_ma)) {
      if (nrow(prices) >= 20) {
        prices$MA20 <- TTR::SMA(prices$Close, n = 20)
        chart <- chart + geom_line(
          data = prices, aes(y = MA20), color = "blue", na.rm = TRUE
        )
      }
      
      if (nrow(prices) >= 50) {
        prices$MA50 <- TTR::SMA(prices$Close, n = 50)
        chart <- chart + geom_line(
          data = prices, aes(y = MA50), color = "orange", na.rm = TRUE
        )
      }
    }
    
    # Buy and sell signals occur when the moving averages cross.
    latest_signal <- "Not enough data (need 50 periods)"
    
    if (nrow(prices) >= 50) {
      short_ma <- TTR::SMA(prices$Close, n = 20)
      long_ma <- TTR::SMA(prices$Close, n = 50)
      gap <- short_ma - long_ma
      previous_gap <- c(NA_real_, head(gap, -1))
      
      prices$Signal <- ifelse(
        is.na(previous_gap), "N/A",
        ifelse(gap > 0 & previous_gap <= 0, "Buy",
               ifelse(gap < 0 & previous_gap >= 0, "Sell", "Hold"))
      )
      
      latest_signal <- tail(prices$Signal, 1)
      if (latest_signal == "N/A") {
        latest_signal <- "Need one more period to detect a crossover"
      }
      
      markers <- prices[prices$Signal %in% c("Buy", "Sell"), ]
      chart <- chart + geom_label(
        data = markers, aes(label = Signal),
        color = "purple", vjust = -0.4, size = 3
      )
    }
    
    chart <- chart + labs(subtitle = paste("Latest signal:", latest_signal))
    chart +
      labs(x = "Date", y = "Price (USD)") +
      theme_minimal()
  })
}

shinyApp(ui, server)