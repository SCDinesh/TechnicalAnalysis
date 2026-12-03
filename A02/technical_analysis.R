# =============================================================================
# technical_analysis.R
# BDA400 Assignment 2: Technical Analysis using R, Preliminary Stage
# Author : Dinesh Samanthipudi Chinnikrishnan
#
# Utility functions to:
#   1. read the portfolio of stock symbols   -> read_portfolio()
#   2. import daily prices with quantmod      -> load_stock_data()
#   3. compute basic statistics               -> calculate_statistics(),
#                                                calculate_portfolio_statistics()
#   4. display the data and statistics        -> display_*(), plot_*()
#
# Usage (from the A02 folder):
#   source("technical_analysis.R")
#   stocks <- load_stock_data("portfolio.txt")
#   stats  <- calculate_portfolio_statistics(stocks)
#   display_statistics(stats)
# =============================================================================

suppressPackageStartupMessages({
  library(quantmod)   # getSymbols(), chartSeries()
  library(TTR)        # SMA()
  library(xts)
  library(zoo)
})

# Default analysis window: one year of daily prices.
DEFAULT_FROM <- as.Date("2025-12-01")
DEFAULT_TO   <- as.Date("2026-12-01")

# -----------------------------------------------------------------------------
# 1. Read the portfolio file
# -----------------------------------------------------------------------------
#' Read stock symbols from a text file (one symbol per line).
#' Blank lines and lines starting with '#' are ignored; symbols are upper-cased
#' and de-duplicated.
read_portfolio <- function(path = "portfolio.txt") {
  if (!file.exists(path)) stop("Portfolio file not found: ", path)
  symbols <- trimws(readLines(path, warn = FALSE))
  symbols <- symbols[symbols != "" & !startsWith(symbols, "#")]
  symbols <- unique(toupper(symbols))
  if (length(symbols) == 0) stop("No symbols found in ", path)
  symbols
}

# -----------------------------------------------------------------------------
# 2. Import and load the stock data
# -----------------------------------------------------------------------------
#' Convert a quantmod xts object to a tidy data frame with clean column names.
xts_to_frame <- function(x, symbol) {
  df <- data.frame(Date = zoo::index(x), zoo::coredata(x), row.names = NULL)
  names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
  df$Symbol <- symbol
  df[, c("Symbol", "Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")]
}

#' Read portfolio.txt and download daily OHLCV data for every symbol from
#' Yahoo Finance with quantmod::getSymbols().
#'
#' @param portfolio_file path to the portfolio text file
#' @param from,to        date range to download
#' @param envir          environment in which a separate data frame per stock
#'                       is created (e.g. AAPL_df); NULL to skip
#' @return a named list of data frames, one per symbol
load_stock_data <- function(portfolio_file = "portfolio.txt",
                            from = DEFAULT_FROM, to = DEFAULT_TO,
                            envir = globalenv()) {
  symbols <- read_portfolio(portfolio_file)
  stocks  <- list()

  for (sym in symbols) {
    message("Downloading ", sym, " ...")
    result <- tryCatch(
      quantmod::getSymbols(sym, src = "yahoo", from = from, to = to,
                           auto.assign = FALSE),
      error = function(e) {
        warning("Could not download ", sym, ": ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(result)) next

    df <- xts_to_frame(result, sym)
    stocks[[sym]] <- df

    # Store a separate data frame per stock, e.g. AAPL_df, GOOGL_df
    if (!is.null(envir)) assign(paste0(make.names(sym), "_df"), df, envir = envir)
  }

  if (length(stocks) == 0) stop("No stock data could be downloaded.")
  message("Loaded ", length(stocks), " of ", length(symbols), " symbols.")
  stocks
}

# -----------------------------------------------------------------------------
# 3. Statistics
# -----------------------------------------------------------------------------
#' Statistical mode. Prices are continuous, so they are rounded first
#' (default: to the nearest dollar) and the most frequent value is returned.
#' Ties are broken by taking the smallest value.
calculate_mode <- function(x, digits = 0) {
  x <- round(x[!is.na(x)], digits)
  if (length(x) == 0) return(NA_real_)
  counts <- table(x)
  as.numeric(names(counts)[which.max(counts)])
}

#' Compute basic statistics for ONE stock's data frame.
#'
#' Adds simple moving-average columns (SMA_20, SMA_50 by default) to the data
#' and summarises the chosen price column.
#'
#' @param df         data frame produced by load_stock_data()
#' @param column     price column to analyse (default "Close")
#' @param ma_windows moving-average windows in trading days
#' @return list(summary = one-row data frame, data = df with SMA columns)
calculate_statistics <- function(df, column = "Close", ma_windows = c(20, 50)) {
  price <- df[[column]]
  n <- length(price)

  for (w in ma_windows) {
    df[[paste0("SMA_", w)]] <- if (n >= w) as.numeric(TTR::SMA(price, n = w)) else NA_real_
  }

  daily_return <- c(NA, diff(price) / head(price, -1))

  summary <- data.frame(
    Symbol        = df$Symbol[1],
    From          = min(df$Date),
    To            = max(df$Date),
    Trading_Days  = n,
    Mean          = mean(price, na.rm = TRUE),
    Median        = median(price, na.rm = TRUE),
    Mode          = calculate_mode(price),
    Std_Dev       = sd(price, na.rm = TRUE),
    Min           = min(price, na.rm = TRUE),
    Max           = max(price, na.rm = TRUE),
    Last_Close    = tail(price, 1),
    stringsAsFactors = FALSE
  )
  for (w in ma_windows) {
    summary[[paste0("SMA_", w, "_Latest")]] <- tail(df[[paste0("SMA_", w)]], 1)
  }
  summary$Daily_Return_Mean_Pct <- 100 * mean(daily_return, na.rm = TRUE)
  summary$Daily_Volatility_Pct  <- 100 * sd(daily_return, na.rm = TRUE)

  list(summary = summary, data = df)
}

#' Apply calculate_statistics() to every stock.
#' @return list(summary = data frame with one row per stock,
#'              data    = named list of data frames with SMA columns)
calculate_portfolio_statistics <- function(stocks, ...) {
  results <- lapply(stocks, calculate_statistics, ...)
  list(
    summary = do.call(rbind, lapply(results, `[[`, "summary")),
    data    = lapply(results, `[[`, "data")
  )
}

# -----------------------------------------------------------------------------
# 4. Display utilities
# -----------------------------------------------------------------------------
fmt_num <- function(x, digits = 2) formatC(x, format = "f", digits = digits, big.mark = ",")

#' Print the first and last rows of one stock's data frame.
display_stock_data <- function(df, n = 5) {
  cat("\n=====", df$Symbol[1], "|", format(min(df$Date)), "to", format(max(df$Date)),
      "|", nrow(df), "trading days =====\n")
  cat("-- First", n, "rows --\n"); print(head(df, n), row.names = FALSE)
  cat("-- Last",  n, "rows --\n"); print(tail(df, n), row.names = FALSE)
  invisible(df)
}

#' Yahoo Finance-style quote summary for the most recent trading day.
quote_summary <- function(df) {
  last <- df[nrow(df), ]
  prev <- df[nrow(df) - 1, ]
  change <- last$Close - prev$Close
  data.frame(
    Symbol           = last$Symbol,
    Date             = format(last$Date),
    Close            = fmt_num(last$Close),
    Change           = sprintf("%+.2f (%+.2f%%)", change, 100 * change / prev$Close),
    Previous_Close   = fmt_num(prev$Close),
    Open             = fmt_num(last$Open),
    Day_Range        = paste(fmt_num(last$Low), "-", fmt_num(last$High)),
    Period_Range     = paste(fmt_num(min(df$Low)), "-", fmt_num(max(df$High))),
    Volume           = fmt_num(last$Volume, 0),
    Avg_Volume       = fmt_num(mean(df$Volume), 0),
    stringsAsFactors = FALSE
  )
}

#' Print a quote summary for every stock.
display_quote_summaries <- function(stocks) {
  out <- do.call(rbind, lapply(stocks, quote_summary))
  rownames(out) <- NULL
  print(out, row.names = FALSE)
  invisible(out)
}

#' Print the statistics table with rounded numbers.
display_statistics <- function(stats) {
  s <- stats$summary
  num <- vapply(s, is.numeric, logical(1))
  s[num] <- lapply(s[num], round, 2)
  rownames(s) <- NULL
  print(s, row.names = FALSE)
  invisible(s)
}

#' Candlestick chart with volume and 20/50-day SMAs (quantmod).
plot_stock_chart <- function(df) {
  x <- xts::xts(df[, c("Open", "High", "Low", "Close", "Volume")], order.by = df$Date)
  quantmod::chartSeries(x, name = df$Symbol[1], theme = quantmod::chartTheme("white"),
                        TA = "addVo(); addSMA(n = 20, col = 'blue'); addSMA(n = 50, col = 'red')")
}

#' Closing price with moving averages (base R).
plot_price_with_sma <- function(df_with_sma) {
  d <- df_with_sma
  plot(d$Date, d$Close, type = "l", lwd = 1.5, col = "black",
       main = paste(d$Symbol[1], "closing price with moving averages"),
       xlab = "Date", ylab = "Price (USD)")
  if ("SMA_20" %in% names(d)) lines(d$Date, d$SMA_20, col = "blue", lwd = 1.5)
  if ("SMA_50" %in% names(d)) lines(d$Date, d$SMA_50, col = "red",  lwd = 1.5)
  abline(h = mean(d$Close), col = "darkgreen", lty = 2)
  legend("topleft", bty = "n", cex = 0.8,
         legend = c("Close", "SMA 20", "SMA 50", "Mean"),
         col = c("black", "blue", "red", "darkgreen"), lty = c(1, 1, 1, 2), lwd = 1.5)
}

#' Growth of $100 invested at the start of the period, all stocks on one chart.
plot_normalized_performance <- function(stocks) {
  norm <- lapply(stocks, function(d) data.frame(Date = d$Date, Value = 100 * d$Close / d$Close[1]))
  ylim <- range(unlist(lapply(norm, `[[`, "Value")))
  cols <- seq_along(norm) + 1
  plot(NULL, xlim = range(do.call(c, lapply(norm, `[[`, "Date"))), ylim = ylim,
       main = "Growth of $100 (closing prices)", xlab = "Date", ylab = "Value ($)")
  for (i in seq_along(norm)) lines(norm[[i]]$Date, norm[[i]]$Value, col = cols[i], lwd = 1.5)
  abline(h = 100, lty = 2, col = "grey50")
  legend("topleft", legend = names(norm), col = cols, lwd = 1.5, bty = "n", cex = 0.8)
}

#' Bar chart comparing mean, median and mode of the closing price.
plot_statistics_comparison <- function(stats) {
  s <- stats$summary
  m <- t(as.matrix(s[, c("Mean", "Median", "Mode")]))
  colnames(m) <- s$Symbol
  barplot(m, beside = TRUE, legend.text = rownames(m),
          args.legend = list(x = "topright", bty = "n", cex = 0.8),
          col = c("steelblue", "orange", "grey60"),
          main = "Mean, median and mode of closing price", ylab = "Price (USD)")
}

# -----------------------------------------------------------------------------
# Run everything when executed as a script:  Rscript technical_analysis.R
# -----------------------------------------------------------------------------
if (sys.nframe() == 0) {
  stocks <- load_stock_data("portfolio.txt")
  for (df in stocks) display_stock_data(df)
  cat("\n===== Quote summary (latest trading day) =====\n")
  display_quote_summaries(stocks)
  stats <- calculate_portfolio_statistics(stocks)
  cat("\n===== Statistics of closing price =====\n")
  display_statistics(stats)
}
