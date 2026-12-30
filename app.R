# =============================================================================
# BDA400 Assignment 6: Technical Analysis using R, Visualization Phase
# Student: Mandar Patel        File: app.R
# Run:  shiny::runApp()  from the repository root
# =============================================================================

# ---- STEP 1: DATA COLLECTION AND SETUP --------------------------------------
# Data source: Yahoo Finance via quantmod::getSymbols(src = "yahoo")
# install.packages(c("shiny", "ggplot2", "quantmod"))   # run once
library(shiny)
library(ggplot2)
library(quantmod)   # also loads xts / zoo / TTR

# Indicators implemented in Assignment 5 (base R, no TTR) are reused here
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

# Fetch historical data with error handling (bad ticker, no network, no rows)
fetch_stock <- function(symbol, from, to) {
  tryCatch({
    x <- getSymbols(symbol, src = "yahoo", from = from, to = to,
                    auto.assign = FALSE, warnings = FALSE)
    x <- na.omit(x)                       # drop missing trading days
    if (NROW(x) == 0) stop("No rows returned")
    x
  }, error = function(e) NULL)
}

# Convert xts to Daily / Weekly / Monthly OHLCV data frame
to_frame <- function(x, time_frame) {
  if (time_frame == "Weekly")  x <- to.weekly(x,  indexAt = "endof", name = "x")
  if (time_frame == "Monthly") x <- to.monthly(x, indexAt = "endof", name = "x")
  data.frame(Date = as.Date(index(x)),
             Open = as.numeric(Op(x)), High = as.numeric(Hi(x)),
             Low  = as.numeric(Lo(x)), Close = as.numeric(Cl(x)),
             Volume = as.numeric(Vo(x)))
}

# Align a shorter indicator (e.g. SMA output) to the full series with NA padding
pad_left <- function(v, n) c(rep(NA_real_, n - length(v)), v)

# ---- STEP 2: SHINY APP SKELETON AND WIDGETS ---------------------------------
ui <- fluidPage(
  titlePanel("Portfolio technical analysis dashboard"),
  sidebarLayout(
    sidebarPanel(width = 3,
      textInput("symbols", "Portfolio symbols (comma separated):", "AAPL, MSFT, SHOP.TO"),
      uiOutput("symbol_picker"),
      dateRangeInput("date_range", "Select Date Range:",
                     start = "2023-01-01", end = "2023-07-01"),
      selectInput("time_frame", "Select Time Frame:",
                  choices = c("Daily", "Weekly", "Monthly")),
      selectInput("chart_type", "Chart type:",
                  choices = c("Line", "Candlestick", "Area")),
      hr(),
      checkboxGroupInput("technical_indicators", "Technical indicators:",
                         choices = c("Moving Averages", "RSI", "MACD"),
                         selected = c("Moving Averages")),
      hr(),
      h4("Trading rule"),
      numericInput("short_n", "Short MA period", 20, min = 2, max = 100),
      numericInput("long_n",  "Long MA period",  50, min = 3, max = 250),
      checkboxInput("rsi_filter", "Confirm with RSI (Buy only if RSI < 70, Sell only if RSI > 30)", TRUE),
      numericInput("rsi_n", "RSI period", 14, min = 2, max = 50),
      checkboxInput("show_hold", "Annotate Hold bars", FALSE)
    ),
    mainPanel(width = 9,
      textOutput("status"),
      plotOutput("stock_chart", height = "420px"),
      conditionalPanel("input.technical_indicators.indexOf('RSI') > -1",
                       plotOutput("rsi_chart", height = "170px")),
      conditionalPanel("input.technical_indicators.indexOf('MACD') > -1",
                       plotOutput("macd_chart", height = "190px")),
      h4("Signals generated"),
      tableOutput("signal_table")
    )
  )
)

server <- function(input, output) {

  symbol_list <- reactive({
    s <- toupper(trimws(unlist(strsplit(input$symbols, ","))))
    s[s != ""]
  })
  output$symbol_picker <- renderUI(
    selectInput("stock_symbol", "Chart symbol:", choices = symbol_list())
  )

  # Fetch with a 300-day buffer before the start date so 50-bar MAs are
  # available from the first visible bar; cached per symbol/date range.
  raw_data <- reactive({
    req(input$stock_symbol, input$date_range)
    validate(need(input$date_range[1] < input$date_range[2], "Start date must be before end date."))
    withProgress(message = paste("Fetching", input$stock_symbol), {
      fetch_stock(input$stock_symbol, input$date_range[1] - 300, input$date_range[2])
    })
  })

  # ---- STEP 4 (logic): indicators + trading rules on the full series -------
  analysed <- reactive({
    x <- raw_data()
    validate(need(!is.null(x), paste0("Could not fetch '", input$stock_symbol,
                  "' from Yahoo Finance. Check the symbol or your connection.")))
    df <- to_frame(x, input$time_frame)
    n  <- nrow(df)
    validate(need(input$short_n < input$long_n, "Short MA period must be less than long MA period."),
             need(n > input$long_n, "Not enough bars for the long MA. Widen the date range or use Daily."))

    df$ShortMA <- pad_left(sma(df$Close, input$short_n), n)
    df$LongMA  <- pad_left(sma(df$Close, input$long_n), n)
    df$RSI     <- rsi(df$Close, input$rsi_n)
    m <- macd(df$Close, 12, 26, 9)
    df$MACD <- m$macd_line; df$MACDSignal <- m$signal_line; df$MACDHist <- m$histogram

    # Moving Average Crossover Trading Rule
    # Buy  when the short MA crosses above the long MA
    # Sell when the short MA crosses below the long MA
    # Hold otherwise (optionally confirmed by RSI)
    ok    <- !is.na(df$LongMA)
    cross <- rep("None", n)
    cross[ok] <- crossover(df$ShortMA[ok], df$LongMA[ok])
    df$Signal <- ifelse(cross == "Up", "Buy", ifelse(cross == "Down", "Sell", "Hold"))
    if (isTRUE(input$rsi_filter)) {
      df$Signal[df$Signal == "Buy"  & !is.na(df$RSI) & df$RSI >= 70] <- "Hold"
      df$Signal[df$Signal == "Sell" & !is.na(df$RSI) & df$RSI <= 30] <- "Hold"
    }
    # Position state, for context in the table
    df$Trend <- ifelse(is.na(df$LongMA), NA,
                       ifelse(df$ShortMA > df$LongMA, "Above", "Below"))

    # Filter to the selected date range only after indicators are computed
    df[df$Date >= input$date_range[1] & df$Date <= input$date_range[2], ]
  })

  output$status <- renderText({
    df <- analysed()
    sprintf("%s | %s bars | %s Buy, %s Sell", input$stock_symbol, nrow(df),
            sum(df$Signal == "Buy"), sum(df$Signal == "Sell"))
  })

  # ---- STEP 2 + 3 + 4: price chart, overlays, annotations ------------------
  output$stock_chart <- renderPlot({
    df <- analysed()
    p <- ggplot(df, aes(x = Date))
    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close), colour = "grey20", linewidth = 0.6)
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(aes(y = Close), fill = "steelblue", alpha = 0.25) +
               geom_line(aes(y = Close), colour = "steelblue4") +
               coord_cartesian(ylim = range(df$Low, df$High))
    } else {
      w <- 0.35 * as.numeric(median(diff(df$Date)))
      df$Dir <- ifelse(df$Close >= df$Open, "Up", "Down")
      p <- p + geom_segment(data = df, aes(xend = Date, y = Low, yend = High), colour = "grey40") +
               geom_rect(data = df, aes(xmin = Date - w, xmax = Date + w,
                         ymin = pmin(Open, Close), ymax = pmax(Open, Close), fill = Dir)) +
               scale_fill_manual(values = c(Up = "forestgreen", Down = "firebrick"), guide = "none")
    }
    # Overlay: Moving Averages (toggle)
    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p + geom_line(aes(y = ShortMA, colour = paste0("SMA ", input$short_n)), na.rm = TRUE) +
               geom_line(aes(y = LongMA,  colour = paste0("SMA ", input$long_n)),  na.rm = TRUE) +
               scale_colour_manual(name = NULL, values = c("darkorange", "purple"))
    }
    # Annotations: Buy / Sell (and optional Hold) labels on the bars
    sig <- df[df$Signal %in% c("Buy", "Sell") | (input$show_hold & df$Signal == "Hold"), ]
    if (nrow(sig) > 0) {
      sig$y   <- ifelse(sig$Signal == "Buy", sig$Low, sig$High)
      sig$lab <- ifelse(sig$Signal == "Hold", "H", sig$Signal)
      p <- p + geom_point(data = sig, aes(y = y), size = 3,
                          shape = ifelse(sig$Signal == "Buy", 24, ifelse(sig$Signal == "Sell", 25, 21)),
                          fill  = ifelse(sig$Signal == "Buy", "green3", ifelse(sig$Signal == "Sell", "red2", "grey70"))) +
               geom_text(data = sig, aes(y = y, label = lab, colour = NULL),
                         vjust = ifelse(sig$Signal == "Buy", 1.8, -1.0),
                         size = ifelse(sig$Signal == "Hold", 2.5, 3.5), fontface = "bold",
                         colour = ifelse(sig$Signal == "Buy", "darkgreen",
                                  ifelse(sig$Signal == "Sell", "red3", "grey50")))
    }
    p + labs(title = paste(input$stock_symbol, "-", input$time_frame, input$chart_type),
             x = NULL, y = "Price") +
        theme_minimal(base_size = 13) + theme(legend.position = "top")
  })

  output$rsi_chart <- renderPlot({
    df <- analysed()
    ggplot(df, aes(Date, RSI)) + geom_line(colour = "steelblue4", na.rm = TRUE) +
      geom_hline(yintercept = c(30, 70), linetype = "dashed", colour = c("darkgreen", "red3")) +
      coord_cartesian(ylim = c(0, 100)) + labs(x = NULL, y = paste0("RSI(", input$rsi_n, ")")) +
      theme_minimal(base_size = 12)
  })

  output$macd_chart <- renderPlot({
    df <- analysed()
    ggplot(df, aes(Date)) +
      geom_col(aes(y = MACDHist, fill = MACDHist >= 0), show.legend = FALSE) +
      geom_line(aes(y = MACD), colour = "black") +
      geom_line(aes(y = MACDSignal), colour = "darkorange") +
      scale_fill_manual(values = c(`TRUE` = "forestgreen", `FALSE` = "firebrick")) +
      labs(x = NULL, y = "MACD(12,26,9)") + theme_minimal(base_size = 12)
  })

  output$signal_table <- renderTable({
    df  <- analysed()
    out <- df[df$Signal %in% c("Buy", "Sell"), c("Date", "Close", "ShortMA", "LongMA", "RSI", "Signal")]
    if (nrow(out) == 0) return(data.frame(Message = "No crossover signals in this range."))
    out$Date <- format(out$Date)
    out
  }, digits = 2)
}

shinyApp(ui, server)
