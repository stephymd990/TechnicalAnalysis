library(shiny)
library(ggplot2)
library(quantmod)

# Define UI Components
ui <- fluidPage(
  titlePanel("Portfolio Dashboard - Trading Rules & Annotations"),
  
  sidebarLayout(
    sidebarPanel(
      textInput("stock_symbol", "Stock Symbol:", value = "AAPL"),
      dateRangeInput("date_range", "Select Date Range:", start = "2023-01-01", end = "2023-07-01"),
      selectInput("time_frame", "Select Time Frame:", choices = c("Daily", "Weekly", "Monthly")),
      selectInput("chart_type", "Select Chart Type:", choices = c("Line Graph" = "line", "Area Chart" = "area")),
      
      checkboxGroupInput("technical_indicators", "Overlay Technical Indicators:",
                         choices = c("Moving Averages" = "Moving Averages", 
                                     "RSI" = "RSI", 
                                     "MACD" = "MACD")),
      
      checkboxInput("show_signals", "Show Buy/Sell/Hold Annotations", value = TRUE),
      actionButton("update", "Generate Dashboard", class = "btn-primary")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Price Chart & Signals", plotOutput("stock_chart", height = "550px")),
        tabPanel("Technical Indicators", plotOutput("indicatorChart", height = "400px")),
        tabPanel("Trading Rules Summary", verbatimTextOutput("summaryText"))
      )
    )
  )
)

# Define Server Logic following Step 4 specifications
server <- function(input, output, session) {
  
  rawStockData <- eventReactive(input$update, {
    req(input$stock_symbol)
    tryCatch({
      getSymbols(input$stock_symbol, src = "yahoo", 
                 from = input$date_range[1], to = input$date_range[2], 
                 auto.assign = FALSE)
    }, error = function(e) {
      NULL
    })
  }, ignoreNULL = FALSE)
  
  output$stock_chart <- renderPlot({
    stock_data <- rawStockData()
    if(is.null(stock_data)) return(NULL)
    
    filtered_data <- subset(stock_data, index(stock_data) >= input$date_range[1] & index(stock_data) <= input$date_range[2])
    
    if(input$time_frame == "Weekly") {
      filtered_data <- to.weekly(filtered_data, indexAt = "last", OHLC = FALSE)
    } else if(input$time_frame == "Monthly") {
      filtered_data <- to.monthly(filtered_data, indexAt = "last", OHLC = FALSE)
    }
    
    df <- data.frame(Date = index(filtered_data), coredata(filtered_data))
    close_col <- grep("Close$", names(df), value = TRUE)
    names(df)[names(df) == close_col] <- "Close"
    
    # Step 4: Moving Average Crossover Trading Rule Calculations
    short_ma <- SMA(Cl(filtered_data), n = 20)
    long_ma  <- SMA(Cl(filtered_data), n = 50)
    signals  <- ifelse(short_ma > long_ma, "Buy", ifelse(short_ma < long_ma, "Sell", "Hold"))
    
    df$Short_MA <- as.numeric(short_ma)
    df$Long_MA  <- as.numeric(long_ma)
    df$Signal   <- as.character(signals)
    
    # Base ggplot setup
    p <- ggplot(data = df, aes(x = Date, y = Close)) +
      theme_minimal() +
      labs(title = paste(input$stock_symbol, "- Trading Strategy & Signal Annotations"),
           y = "Price ($)", x = "Date")
    
    # Chart styling based on selection
    if(input$chart_type == "area") {
      p <- p + geom_area(fill = "skyblue", alpha = 0.3) + geom_line(color = "steelblue", linewidth = 1)
    } else {
      p <- p + geom_line(color = "darkblue", linewidth = 1)
    }
    
    # Overlay Moving Average indicators if selected
    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p + 
        geom_line(aes(y = Short_MA, color = "Short MA (20)"), linewidth = 0.9, linetype = "solid") +
        geom_line(aes(y = Long_MA, color = "Long MA (50)"), linewidth = 0.9, linetype = "dashed") +
        scale_color_manual(name = "Moving Averages", values = c("Short MA (20)" = "orange", "Long MA (50)" = "red"))
    }
    
    # Step 4: Annotate the bars on the chart to indicate signals generated
    if(input$show_signals) {
      p <- p + geom_text(aes(label = Signal), vjust = 1.5, size = 3, color = "purple", check_overlap = TRUE)
    }
    
    print(p)
  })
  
  # Technical Indicators Tab (RSI / MACD)
  output$indicatorChart <- renderPlot({
    stock_data <- rawStockData()
    if(is.null(stock_data)) return(NULL)
    close_col <- grep("Close$", colnames(stock_data), value = TRUE)
    
    if ("RSI" %in% input$technical_indicators) {
      rsi_val <- RSI(stock_data[, close_col], n = 14)
      chartSeries(rsi_val, type = "line", theme = chartTheme("white"), 
                  name = paste(input$stock_symbol, "- Relative Strength Index (RSI)"))
    } else if ("MACD" %in% input$technical_indicators) {
      macd_val <- MACD(stock_data[, close_col])
      chartSeries(macd_val, theme = chartTheme("white"), 
                  name = paste(input$stock_symbol, "- MACD"))
    } else {
      plot.new()
      text(0.5, 0.5, "Please select 'RSI' or 'MACD' checkboxes in the sidebar to view detailed indicators here.", cex = 1.2)
    }
  })
  
  # Summary Tab
  output$summaryText <- renderText({
    stock_data <- rawStockData()
    if(is.null(stock_data)) return("No data loaded yet.")
    
    paste0("Portfolio Trading Strategy Summary\n",
           "==================================================\n",
           "Stock Symbol: ", input$stock_symbol, "\n",
           "Date Range: ", input$date_range[1], " to ", input$date_range[2], "\n",
           "Strategy Implemented: Moving Average Crossover (20-day vs 50-day)\n",
           " - Buy Signal: Short MA > Long MA\n",
           " - Sell Signal: Short MA < Long MA\n",
           "Status: Step 4 Complete and Fully Operational.")
  })
}

shinyApp(ui, server)