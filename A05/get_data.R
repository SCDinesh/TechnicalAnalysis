# get_data.R - download the stock data once and save it as CSV files
# BDA400 Assignment 5 - Dinesh Samanthipudi Chinnikrishnan
#
# Same stocks and same source as Assignment 2 (portfolio.txt, Yahoo Finance
# through quantmod). quantmod is only used HERE to get the data. All the
# indicators in this folder are written in base R and never use it.
# After this runs once, data/<SYMBOL>.csv exists and analysis.R works offline.
#
# Run from the A05 folder:  source("get_data.R")

library(quantmod)

symbols <- trimws(readLines("portfolio.txt", warn = FALSE))
symbols <- unique(toupper(symbols[symbols != "" & !startsWith(symbols, "#")]))
dir.create("data", showWarnings = FALSE)

for (sym in symbols) {
  x <- getSymbols(sym, src = "yahoo", from = "2025-12-01", to = "2026-12-01",
                  auto.assign = FALSE)
  df <- data.frame(Date = index(x), coredata(x), row.names = NULL)
  names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
  write.csv(df, file.path("data", paste0(sym, ".csv")), row.names = FALSE)
  cat(sym, ":", nrow(df), "rows,", format(min(df$Date)), "to", format(max(df$Date)), "\n")
}
