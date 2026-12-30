# BDA400 Assignment 6: Technical Analysis using R, Visualization Phase

**Student:** Shirish Patel
**Repository:** https://github.com/shirishfca1952-cmd/TechnicalAnalysisA06

An R Shiny portfolio dashboard that fetches Yahoo Finance data with `quantmod`,
plots it as a line, candlestick, or area chart with `ggplot2`, overlays the
indicators built in Assignment 5 (moving averages, RSI, MACD), and annotates
Buy and Sell signals from a moving average crossover rule.

## Run

```r
install.packages(c("shiny", "ggplot2", "quantmod"))
shiny::runApp()      # from the repository root
```

## Structure (maps to the assignment steps)

|Step|Where|
|-|-|
|1 Data collection and setup|`app.R`, section STEP 1 (`fetch\_stock()`, `to\_frame()`)|
|2 Visualizing stock data|`app.R`, `ui` and `output$stock\_chart`|
|3 Overlay technical indicators|`output$stock\_chart` (MAs), `output$rsi\_chart`, `output$macd\_chart`|
|4 Trading rules and annotations|`analysed()` reactive and annotation layer in `output$stock\_chart`|
|Indicator functions (Assignment 5, base R)|`R/sma.R`, `R/ema.R`, `R/macd.R`, `R/rsi.R`, `R/crossover.R`, `R/crossunder.R`|

## Features

* Multiple symbols (portfolio) with a chart symbol picker; invalid symbols and
network errors show a message instead of crashing.
* Date range, Daily/Weekly/Monthly time frame, and chart type selectors.
* Each indicator can be turned on and off. RSI and MACD use their own panels
because their scales (0 to 100, and around 0) do not fit the price axis.
* Trading rule: Buy when the short SMA crosses above the long SMA, Sell when it
crosses below, otherwise Hold. Periods are adjustable; optional RSI
confirmation suppresses Buys when RSI is 70 or above and Sells when RSI is 30
or below. Signals are annotated on the bars and listed in a table.
* Data is fetched with a 300-day buffer before the start date so long moving
averages are available from the first visible bar.

## Notes

* The assignment's `geom\_ma()`, `geom\_rsi()`, `geom\_macd()` are placeholders,
not real ggplot2 functions; they are implemented here with `geom\_line()` and
`geom\_col()` on the Assignment 5 indicator outputs.
* The example rule in the handout labels every bar Buy or Sell by MA position.
This app labels only the crossover bars, which matches the rule's wording
("crosses above / below") and keeps the chart readable.

