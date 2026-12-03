# A06: Technical Analysis using R, Visualization Phase

**Name:** Dinesh Samanthipudi Chinnikrishnan
**Course:** BDA400 - Data Science Tools and Techniques, CDI College
**Assignment:** Assignment 6 - Technical Analysis using R, Visualization Phase (15%)
**Repository:** https://github.com/SCDinesh/TechnicalAnalysis/tree/main/A06

## What this is

The third and last stage of my technical analysis project (stage 1 is [`A02/`](../A02),
stage 2 is [`A05/`](../A05)). It's a portfolio dashboard made with **R Shiny**, **ggplot2**
and **quantmod**. It downloads stock prices from Yahoo Finance, draws them as a candlestick,
line, area or OHLC bar chart, puts my own indicators from A05 on top (moving averages,
Bollinger Bands, volume, RSI, MACD - each one can be turned on and off) and runs a trading
rule that marks every bar as **Buy**, **Sell** or **Hold** and annotates the signals on the chart.

![Dashboard](screenshots/02_candlestick_ma_rsi_macd.jpg)

## How to run

1. Open RStudio, open `app.R` from this folder and click **Run App**
   (or in the console: `shiny::runApp("path/to/A06")`).
2. The first time, the script installs `shiny`, `ggplot2` and `quantmod` if they are missing.
3. It needs internet for Yahoo Finance. Without internet, pick **Saved CSV files (offline)**
   (the 5 portfolio stocks are saved in `data/`), or the app switches to them by itself.

## What the app can do

| Part of the assignment | In the app |
|---|---|
| Step 1 - Data collection | Yahoo Finance via `getSymbols()`, any symbol (portfolio list or typed in), CSV backup source, error messages for bad symbols / no internet, rows with missing values removed, extra history fetched so indicators are ready on the first day |
| Step 2 - Visualizing | Date range, time frame (Daily / Weekly / Monthly), chart type (Candlestick / Line / Area / OHLC bars) |
| Step 3 - Indicators | Moving averages (SMA or EMA, any periods), Bollinger Bands, Volume, RSI, MACD - tick boxes to turn each one on / off, all settings editable |
| Step 4 - Trading rules | 3 rules: moving average crossover, MACD crossover + RSI filter, RSI overbought / oversold. BUY / SELL labels on the signal bars, shaded areas while holding the stock, optional B / S / H letter on every bar |
| Extra tabs | Signals (table + what the rule would have made), Portfolio (all 5 stocks + performance chart), Data (source used, rows, last 15 bars) |
| Extra | "Save this view as a link" button (Shiny bookmarking) |

## Files

| File | What it is |
|---|---|
| `app.R` | The whole dashboard, split into STEP 1 - STEP 4 sections plus the UI and server |
| `indicators/` | My 9 indicator functions from A05 (base R), used by the app |
| `data/` | Saved Yahoo data for the 5 portfolio stocks (backup / offline source) |
| `portfolio.txt` | My portfolio: AAPL, MSFT, GOOGL, AMZN, TSLA |
| `screenshots/` | Screenshots of the app running |
| `Samanthipudi_Chinnikrishnan_Dinesh_CA_BDA400_A06.pdf` | Report with cover page, explanations and screenshots |

## AI Assistance Declaration

I used Claude (Anthropic, Opus 5.5) in December 2026 to help plan the app layout, write parts
of the ggplot code (stacked panels, candlesticks) and debug. I ran and tested every option of
the app myself and checked the signals against my A05 results. I am responsible for the
accuracy and originality of this work.

The trading rules are only there to show the indicators working - this is not investment advice.
