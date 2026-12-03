# A05: Technical Analysis using R, Development Phase

Second stage of my technical analysis project (the first stage is in [`A02/`](../A02)).
Here I wrote the technical indicators myself in **base R** (no TTR, no quantmod inside the
functions), tested them, and used them on my portfolio (AAPL, MSFT, GOOGL, AMZN, TSLA) to
build filters, a stock screen and simple buy/sell rules.

Dinesh Samanthipudi Chinnikrishnan - BDA400, CDI College

## Files

One R file per indicator, function names exactly as in the assignment templates:

| File | Function | What it returns |
|------|----------|-----------------|
| `sma.R` | `sma(data, period)` | Simple moving average, one value per full window (length = n - period + 1) |
| `ema.R` | `ema(data, period)` | Exponential moving average, same length as data, starts at the first value |
| `macd.R` | `macd(data, short_period, long_period, signal_period)` | list: `macd_line`, `signal_line`, `histogram` |
| `stdev.R` | `stdev(data)` | Population standard deviation (divides by n) |
| `linreg.R` | `linreg(regressionSource, regressionLength, regressionOffset)` | list: `slope`, `intercept`, `predicted_values` |
| `rsi.R` | `rsi(data, period)` | RSI with Wilder smoothing, NA for the first `period` values |
| `stoch_rsi.R` | `stoch_rsi(data, period, k_period, d_period)` | list: `k_line` (%K), `d_line` (%D) |
| `crossover.R` | `crossover(arr1, arr2)` | `"Up"` / `"Down"` / `"None"` for each point |
| `crossunder.R` | `crossunder(arr1, arr2)` | `"True"` / `"False"` (first point `"None"`) |

Other files:

| File | Purpose |
|------|---------|
| `test_indicators.R` | Tests every function: examples from the instructions, hand calculations, comparison with `sd()`, `lm()` and TTR, edge cases |
| `get_data.R` | Downloads one year of daily prices (2025-12-01 to 2026-11-30) with quantmod and saves `data/<SYMBOL>.csv` |
| `analysis.R` | Builds a data frame per stock, adds all indicators, filters (time period / time frame / data source), stock screen, trading rules, charts |
| `portfolio.txt` | The 5 stock symbols |
| `data/` | The downloaded CSV files (so the analysis works without internet) |
| `output/` | Results: indicator tables per stock, `stock_screen.csv`, `trading_signals.csv`, `rule_results.csv`, charts, and the console logs `test_log.txt` and `analysis_log.txt` |
| `screenshots/` | RStudio screenshots of the tests and the analysis running |

## How to run

Open RStudio and set the working directory to this `A05` folder (Session > Set Working
Directory > Choose Directory), then:

```r
# 1. test all 9 indicators - should end with "ALL TESTS PASSED"
source("test_indicators.R")

# 2. (only if data/ is empty) download the stock data - needs quantmod + internet
# install.packages("quantmod")
source("get_data.R")

# 3. run the analysis on the portfolio - writes everything to output/
source("analysis.R")
```

To use a single indicator on its own:

```r
source("sma.R")
sma(c(10, 12, 15, 20, 18, 22, 25, 24, 21), period = 3)
# 12.33333 15.66667 17.66667 20.00000 21.66667 23.66667 23.33333

source("macd.R")   # loads ema.R by itself if needed
macd(c(100, 105, 110, 115, 120, 125, 130), short_period = 3, long_period = 5, signal_period = 2)
```

`macd.R` needs `ema.R`, and `stoch_rsi.R` needs `rsi.R` and `sma.R`. They load them
automatically as long as the working directory is this folder.

## Things to know

- `stdev()` divides by **n** like the formula in the instructions. R's `sd()` divides by
  n - 1, so `sd()` is slightly bigger (`stdev(x) * sqrt(n/(n-1)) == sd(x)`).
- `ema()` starts from the first price (pseudocode). `TTR::EMA` starts from an SMA, so the
  first values differ but they become the same after a while (tested in `test_indicators.R`).
- `linreg()` uses the start/end index from the pseudocode, which with offset 0 takes
  `regressionLength + 1` points, and an offset moves both ends of the window.
- `stoch_rsi()` uses the min/max RSI of the whole series (pseudocode), not a rolling 14-day window.
- The trading rules are only to show the indicators working together - not investment advice.
