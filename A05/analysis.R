# analysis.R - use my indicators on the portfolio: data frames, filters,
#              stock screen and trading rules
# BDA400 Assignment 5 - Dinesh Samanthipudi Chinnikrishnan
#
# Run from the A05 folder (after get_data.R has made the data/ CSVs):
#   source("analysis.R")
# Only base R is used here (read.csv, data frames, loops, base graphics).
# Results go to output/ (CSV files + charts).

for (f in c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R", "rsi.R",
            "stoch_rsi.R", "crossover.R", "crossunder.R")) source(f)
dir.create("output", showWarnings = FALSE)


# ===========================================================================
# 1. Data frames - one per stock symbol
# ===========================================================================
load_stock_frames <- function(portfolio_file = "portfolio.txt", data_dir = "data") {
  symbols <- trimws(readLines(portfolio_file, warn = FALSE))
  symbols <- unique(toupper(symbols[symbols != "" & !startsWith(symbols, "#")]))
  frames <- list()
  for (sym in symbols) {
    path <- file.path(data_dir, paste0(sym, ".csv"))
    if (!file.exists(path)) { warning("no data file for ", sym, " - run get_data.R"); next }
    df <- read.csv(path, stringsAsFactors = FALSE)
    df$Date <- as.Date(df$Date)
    df$Symbol <- sym
    df <- df[order(df$Date), c("Symbol", "Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")]
    rownames(df) <- NULL
    frames[[sym]] <- df
    assign(paste0(sym, "_df"), df, envir = globalenv())   # AAPL_df, MSFT_df, ...
  }
  frames
}


# ===========================================================================
# 2. Filters - time period, time frame, data source
# ===========================================================================
# time period: keep rows between two dates
filter_period <- function(df, from = NULL, to = NULL) {
  keep <- rep(TRUE, nrow(df))
  if (!is.null(from)) keep <- keep & df$Date >= as.Date(from)
  if (!is.null(to))   keep <- keep & df$Date <= as.Date(to)
  out <- df[keep, ]; rownames(out) <- NULL; out
}

# time frame: daily -> weekly or monthly bars
# (open = first open, high = max, low = min, close = last close, volume = sum)
to_timeframe <- function(df, timeframe = c("daily", "weekly", "monthly")) {
  timeframe <- match.arg(timeframe)
  if (timeframe == "daily") return(df)
  key <- if (timeframe == "weekly") as.character(cut(df$Date, "week")) else format(df$Date, "%Y-%m")
  groups <- split(seq_len(nrow(df)), key)
  out <- do.call(rbind, lapply(groups, function(i) data.frame(
    Symbol = df$Symbol[i[1]], Date = df$Date[max(i)],
    Open = df$Open[i[1]], High = max(df$High[i]), Low = min(df$Low[i]),
    Close = df$Close[max(i)], Volume = sum(df$Volume[i]), Adjusted = df$Adjusted[max(i)])))
  out <- out[order(out$Date), ]; rownames(out) <- NULL; out
}

# data source: which price the indicators are calculated on
get_source <- function(df, source = "Close") {
  switch(source,
         Open = df$Open, High = df$High, Low = df$Low, Close = df$Close,
         Adjusted = df$Adjusted,
         HL2  = (df$High + df$Low) / 2,                 # middle of the day's range
         HLC3 = (df$High + df$Low + df$Close) / 3,      # "typical price"
         stop("unknown source: ", source))
}


# ===========================================================================
# 3. Add all indicators to a stock's data frame
# ===========================================================================
# sma() and the stoch_rsi() lines are shorter than the data (they drop the
# incomplete windows), so pad them with NA at the front to line up with dates
pad_front <- function(x, n) c(rep(NA_real_, n - length(x)), x)

rolling_stdev <- function(x, period) {
  out <- rep(NA_real_, length(x))
  if (length(x) >= period) for (i in period:length(x)) out[i] <- stdev(x[(i - period + 1):i])
  out
}
rolling_slope <- function(x, period) {        # slope of linreg over the last 'period' bars
  out <- rep(NA_real_, length(x))
  if (length(x) > period) for (i in (period + 1):length(x)) out[i] <- linreg(x[1:i], period, 0)$slope
  out
}

add_indicators <- function(df, source = "Close") {
  p <- get_source(df, source)
  n <- length(p)
  df$Source    <- source
  df$SMA20     <- if (n >= 20) pad_front(sma(p, 20), n) else NA_real_
  df$SMA50     <- if (n >= 50) pad_front(sma(p, 50), n) else NA_real_
  df$EMA12     <- ema(p, 12)
  df$EMA26     <- ema(p, 26)
  m <- macd(p, 12, 26, 9)
  df$MACD      <- m$macd_line
  df$MACD_Sig  <- m$signal_line
  df$MACD_Hist <- m$histogram
  df$RSI14     <- rsi(p, 14)
  s <- stoch_rsi(p, 14, 3, 3)
  df$StochK    <- pad_front(s$k_line, n)
  df$StochD    <- pad_front(s$d_line, n)
  df$StDev20   <- rolling_stdev(p, 20)
  df$Slope20   <- rolling_slope(p, 20)
  df
}


# ===========================================================================
# 4. Stock screen - which stocks meet my criteria on the latest day
# ===========================================================================
# My criteria (a stock "passes" if all four are TRUE):
#   - Close above the 50-day SMA          (in an uptrend)
#   - MACD line above its signal line     (momentum is positive)
#   - RSI between 30 and 70               (not overbought / oversold)
#   - 20-day regression slope above 0     (recent prices rising)
screen_stocks <- function(ind_frames) {
  rows <- lapply(ind_frames, function(d) {
    last <- d[nrow(d), ]
    data.frame(Symbol = last$Symbol, Date = last$Date, Close = round(last$Close, 2),
               SMA50 = round(last$SMA50, 2), RSI14 = round(last$RSI14, 1),
               MACD_minus_Signal = round(last$MACD - last$MACD_Sig, 3),
               Slope20 = round(last$Slope20, 3),
               Above_SMA50 = last$Close > last$SMA50,
               MACD_Bullish = last$MACD > last$MACD_Sig,
               RSI_OK = last$RSI14 > 30 & last$RSI14 < 70,
               Slope_Up = last$Slope20 > 0)
  })
  out <- do.call(rbind, rows)
  out$Passes <- with(out, Above_SMA50 & MACD_Bullish & RSI_OK & Slope_Up)
  rownames(out) <- NULL
  out
}


# ===========================================================================
# 5. Trading rules - automated BUY / SELL signals
# ===========================================================================
# Rule A (trend):    BUY  when SMA20 crosses over SMA50   (crossover "Up")
#                    SELL when SMA20 crosses under SMA50  (crossunder "True")
# Rule B (momentum): BUY  when MACD crosses over its signal line and RSI < 70
#                    SELL when MACD crosses under its signal line, or RSI goes above 70
#
# Warm-up: my ema() starts from the first price, so the MACD lines are not
# reliable for the first 26 + 9 = 35 bars. The first run gave a SELL on day 3
# of AAPL because of that, so Rule B ignores the first 'warmup' bars.
# (Rule A doesn't need this - SMA50 is NA for the first 49 bars anyway.)
trading_signals <- function(d, warmup = 35) {
  n <- nrow(d)
  ready  <- seq_len(n) > warmup
  a_buy  <- crossover(d$SMA20, d$SMA50) == "Up"
  a_sell <- crossunder(d$SMA20, d$SMA50) == "True"
  b_buy  <- ready & crossover(d$MACD, d$MACD_Sig) == "Up" & !is.na(d$RSI14) & d$RSI14 < 70
  b_sell <- ready & (crossunder(d$MACD, d$MACD_Sig) == "True" |
                     crossover(d$RSI14, rep(70, n)) == "Up")
  sig <- rbind(
    data.frame(Date = d$Date[a_buy],  Rule = "A trend",    Signal = rep("BUY",  sum(a_buy))),
    data.frame(Date = d$Date[a_sell], Rule = "A trend",    Signal = rep("SELL", sum(a_sell))),
    data.frame(Date = d$Date[b_buy],  Rule = "B momentum", Signal = rep("BUY",  sum(b_buy))),
    data.frame(Date = d$Date[b_sell], Rule = "B momentum", Signal = rep("SELL", sum(b_sell))))
  if (nrow(sig) == 0) return(cbind(Symbol = character(0), sig, Close = numeric(0)))
  sig$Symbol <- d$Symbol[1]
  sig$Close  <- round(d$Close[match(sig$Date, d$Date)], 2)
  sig <- sig[order(sig$Date, sig$Rule), c("Symbol", "Date", "Rule", "Signal", "Close")]
  rownames(sig) <- NULL
  sig
}

# Quick check of what a rule would have done (long only, buy at the close on
# a BUY, sell at the close on the next SELL, still-open trade closed on the
# last day). Just to see if the signals make sense - not a real backtest,
# no fees or slippage.
rule_result <- function(d, sig, rule) {
  s <- sig[sig$Rule == rule, ]
  in_trade <- FALSE; growth <- 1; trades <- 0
  for (k in seq_len(nrow(s))) {
    if (!in_trade && s$Signal[k] == "BUY")  { buy <- s$Close[k]; in_trade <- TRUE }
    else if (in_trade && s$Signal[k] == "SELL") {
      growth <- growth * s$Close[k] / buy; trades <- trades + 1; in_trade <- FALSE }
  }
  if (in_trade) { growth <- growth * d$Close[nrow(d)] / buy; trades <- trades + 1 }
  c(trades = trades, return_pct = round(100 * (growth - 1), 2))
}


# ===========================================================================
# 6. Run everything
# ===========================================================================
frames <- load_stock_frames()
cat("Loaded", length(frames), "stocks:", paste(names(frames), collapse = ", "), "\n")
for (d in frames) cat(sprintf("  %-5s %d rows  %s to %s\n", d$Symbol[1], nrow(d),
                              format(min(d$Date)), format(max(d$Date))))

ind <- lapply(frames, add_indicators, source = "Close")
for (sym in names(ind)) write.csv(ind[[sym]], file.path("output", paste0("indicators_", sym, ".csv")), row.names = FALSE)

cat("\n----- AAPL, last 5 days with indicators -----\n")
show_cols <- c("Date", "Close", "SMA20", "SMA50", "EMA12", "MACD", "MACD_Sig", "RSI14", "StochK", "StochD", "StDev20", "Slope20")
a5 <- tail(ind$AAPL[, show_cols], 5); a5[-1] <- lapply(a5[-1], round, 2); print(a5, row.names = FALSE)

cat("\n----- Filters -----\n")
aapl_h2 <- filter_period(frames$AAPL, "2026-06-01", "2026-11-30")
cat("time period  : AAPL 2026-06-01 to 2026-11-30 ->", nrow(aapl_h2), "daily rows\n")
aapl_w <- to_timeframe(frames$AAPL, "weekly")
aapl_m <- to_timeframe(frames$AAPL, "monthly")
cat("time frame   : AAPL daily", nrow(frames$AAPL), "rows -> weekly", nrow(aapl_w), "-> monthly", nrow(aapl_m), "\n")
cat("data source  : last RSI14 of AAPL on Close =", round(tail(rsi(get_source(frames$AAPL, "Close"), 14), 1)),
    "| on HLC3 =", round(tail(rsi(get_source(frames$AAPL, "HLC3"), 14), 1)),
    "| on Open =", round(tail(rsi(get_source(frames$AAPL, "Open"), 14), 1)), "\n")
wk <- add_indicators(aapl_w, "Close")
cat("weekly AAPL  : last weekly RSI14 =", round(tail(wk$RSI14, 1), 1),
    " SMA20 =", round(tail(wk$SMA20, 1), 2),
    " SMA50 =", round(tail(wk$SMA50, 1), 2), "(only", sum(!is.na(wk$SMA50)), "weekly SMA50 values - 53 weeks is just enough)\n")
cat("monthly AAPL :\n"); m <- aapl_m[, c("Date", "Open", "High", "Low", "Close")]; m[-1] <- lapply(m[-1], round, 2); print(m, row.names = FALSE)

cat("\n----- Stock screen (latest day) -----\n")
scr <- screen_stocks(ind)
print(scr, row.names = FALSE)
write.csv(scr, "output/stock_screen.csv", row.names = FALSE)
cat("Stocks passing all 4 criteria:", if (any(scr$Passes)) paste(scr$Symbol[scr$Passes], collapse = ", ") else "none", "\n")

cat("\n----- Trading signals -----\n")
sigs <- lapply(ind, trading_signals)
all_sig <- do.call(rbind, sigs); rownames(all_sig) <- NULL
write.csv(all_sig, "output/trading_signals.csv", row.names = FALSE)
cat("signals per stock and rule:\n"); print(table(all_sig$Symbol, paste(all_sig$Rule, all_sig$Signal)))
cat("\nAAPL signals:\n"); print(sigs$AAPL, row.names = FALSE)

cat("\nWhat the rules would have done (long only, no fees):\n")
res <- do.call(rbind, lapply(names(ind), function(s) {
  d <- ind[[s]]
  data.frame(Symbol = s,
             BuyHold_pct = round(100 * (d$Close[nrow(d)] / d$Close[1] - 1), 2),
             RuleA_trades = rule_result(d, sigs[[s]], "A trend")[["trades"]],
             RuleA_pct    = rule_result(d, sigs[[s]], "A trend")[["return_pct"]],
             RuleB_trades = rule_result(d, sigs[[s]], "B momentum")[["trades"]],
             RuleB_pct    = rule_result(d, sigs[[s]], "B momentum")[["return_pct"]])
}))
print(res, row.names = FALSE)
write.csv(res, "output/rule_results.csv", row.names = FALSE)


# ===========================================================================
# 7. Charts (base graphics)
# ===========================================================================
plot_indicators <- function(d, sig, file) {
  png(file, width = 1600, height = 1500, res = 150)
  op <- par(mfrow = c(4, 1), mar = c(2, 4.5, 2.5, 1), oma = c(2, 0, 0, 0))
  plot(d$Date, d$Close, type = "l", lwd = 1.4, xlab = "", ylab = "Price ($)",
       main = paste(d$Symbol[1], "- close with SMA 20/50 and Rule A signals"))
  lines(d$Date, d$SMA20, col = "blue"); lines(d$Date, d$SMA50, col = "red")
  sa <- sig[sig$Rule == "A trend", ]
  points(sa$Date[sa$Signal == "BUY"],  sa$Close[sa$Signal == "BUY"],  pch = 24, bg = "green3", cex = 1.6)
  points(sa$Date[sa$Signal == "SELL"], sa$Close[sa$Signal == "SELL"], pch = 25, bg = "red", cex = 1.6)
  legend("topleft", c("Close", "SMA20", "SMA50", "BUY", "SELL"), col = c("black", "blue", "red", "black", "black"),
         lty = c(1, 1, 1, NA, NA), pch = c(NA, NA, NA, 24, 25), pt.bg = c(NA, NA, NA, "green3", "red"), bty = "n", cex = 0.8)
  plot(d$Date, d$MACD, type = "l", col = "blue", xlab = "", ylab = "MACD", main = "MACD (12, 26, 9)",
       ylim = range(c(d$MACD, d$MACD_Sig, d$MACD_Hist)))
  rect(d$Date - 0.4, 0, d$Date + 0.4, d$MACD_Hist, col = ifelse(d$MACD_Hist >= 0, "grey60", "grey80"), border = NA)
  lines(d$Date, d$MACD, col = "blue"); lines(d$Date, d$MACD_Sig, col = "orange"); abline(h = 0, lty = 3)
  legend("topleft", c("MACD", "Signal", "Histogram"), col = c("blue", "orange", "grey60"), lty = c(1, 1, NA), pch = c(NA, NA, 15), bty = "n", cex = 0.8)
  plot(d$Date, d$RSI14, type = "l", col = "purple", ylim = c(0, 100), xlab = "", ylab = "RSI", main = "RSI (14)")
  abline(h = c(30, 70), lty = 2, col = "grey40")
  plot(d$Date, d$StochK, type = "l", col = "darkgreen", ylim = c(0, 1), xlab = "", ylab = "StochRSI", main = "Stochastic RSI (14, 3, 3)")
  lines(d$Date, d$StochD, col = "orange"); abline(h = c(0.2, 0.8), lty = 2, col = "grey40")
  legend("topleft", c("%K", "%D"), col = c("darkgreen", "orange"), lty = 1, bty = "n", cex = 0.8)
  par(op); dev.off()
}
for (s in names(ind)) plot_indicators(ind[[s]], sigs[[s]], file.path("output", paste0("chart_", s, ".png")))
cat("\nSaved charts and CSV files in output/\n")
