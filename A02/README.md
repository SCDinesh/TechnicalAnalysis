# A02: Technical Analysis using R, Preliminary Stage

Loads the stocks listed in `portfolio.txt`, downloads one year of daily prices
(2025-12-01 to 2026-11-30) from Yahoo Finance with **quantmod**, computes basic
statistics and displays the data and charts.

## Files

| File | Purpose |
|------|---------|
| `portfolio.txt` | Stock symbols, one per line (AAPL, MSFT, GOOGL, AMZN, TSLA) |
| `technical_analysis.R` | Functions for importing data, computing statistics and displaying output |
| `A02_TechnicalAnalysis.Rmd` | R Markdown file that runs the functions and displays data, statistics and charts |
| `A02_TechnicalAnalysis.html` | Knitted output of the R Markdown file |
| `Samanthipudi_Chinnikrishnan_Dinesh_BDA400_A02_Report.docx` | Assignment report with step-by-step screenshots |
| `screenshots/` | Screenshots used in the report |
| `evidence/` | Console logs from package installation and the script run |

## Functions

| Function | Description |
|----------|-------------|
| `read_portfolio()` | Reads `portfolio.txt`, ignoring blank lines and `#` comments |
| `load_stock_data()` | Downloads each symbol with `quantmod::getSymbols()` and returns a named list of data frames; also creates `AAPL_df`, `MSFT_df`, … |
| `calculate_statistics()` | For one stock: 20/50-day SMA, mean, median, mode, standard deviation, min, max, daily return and volatility |
| `calculate_portfolio_statistics()` | Applies `calculate_statistics()` to every stock and returns one summary data frame |
| `display_stock_data()` | Prints the first and last rows of a stock's data frame |
| `display_quote_summaries()` | Yahoo Finance-style quote summary (close, change, day range, volume, …) |
| `display_statistics()` | Prints the statistics table |
| `plot_stock_chart()` | Candlestick chart with volume and 20/50-day SMAs |
| `plot_price_with_sma()` | Closing price with SMAs and mean line |
| `plot_normalized_performance()` | Growth of $100 for all stocks |
| `plot_statistics_comparison()` | Mean vs median vs mode bar chart |

## How to run

```r
setwd("A02")
source("technical_analysis.R")
stocks <- load_stock_data("portfolio.txt")
stats  <- calculate_portfolio_statistics(stocks)
display_statistics(stats)
```

Or knit `A02_TechnicalAnalysis.Rmd` in RStudio to produce the full HTML report.
