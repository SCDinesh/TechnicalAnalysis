# app.R - Portfolio dashboard in R Shiny
# BDA400 Assignment 6 - Technical Analysis using R, Visualization Phase
# Dinesh Samanthipudi Chinnikrishnan - CDI College
#
# Third stage of my technical analysis project (A02 = setup, A05 = my own
# indicators in base R, A06 = this dashboard).
#
# How to run: open this file in RStudio and click "Run App", or in the console
#   shiny::runApp("path/to/A06")
#
# The code is split into the same sections as the assignment:
#   STEP 1 - Data collection and setup      (packages, Yahoo Finance, error handling)
#   STEP 2 - Visualizing stock data         (widgets, chart types, time frames)
#   STEP 3 - Overlay technical indicators   (MA, Bollinger, Volume, RSI, MACD - on/off)
#   STEP 4 - Trading rules and annotations  (Buy / Sell / Hold signals on the bars)
#   SHINY APP - the UI and the server that put the 4 steps together
#
# AI Assistance Declaration: I used Claude (Anthropic, Opus 5.5) in December
# 2026 to help plan the app layout, write parts of the ggplot code (the stacked
# panels and the candlesticks) and debug. I tested every option in the app
# myself and checked the signals against my A05 results. I am responsible for
# the accuracy and originality of this work.


# =============================================================================
# STEP 1 - DATA COLLECTION AND SETUP
# =============================================================================

# 1a. Packages ----------------------------------------------------------------
# install anything that is missing (only happens the first time)
needed  <- c("shiny", "ggplot2", "quantmod")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) install.packages(missing)

library(shiny)
library(ggplot2)
suppressPackageStartupMessages(library(quantmod))   # also loads xts / zoo / TTR

# 1b. My own indicators from Assignment 5 (base R, one file each) -------------
# ema.R has to be loaded before macd.R, and rsi.R + sma.R before stoch_rsi.R
for (f in c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R", "rsi.R",
            "stoch_rsi.R", "crossover.R", "crossunder.R")) {
  source(file.path("indicators", f), local = FALSE)
}

# 1c. Data source and portfolio -------------------------------------------------
# Main source: Yahoo Finance through quantmod.
# Backup source: the CSV files in data/ (the same Yahoo data I saved in A05).
# If Yahoo can't be reached (no internet, symbol typo, Yahoo down) the app
# falls back to the CSV file and tells the user.
portfolio <- trimws(readLines("portfolio.txt", warn = FALSE))
portfolio <- unique(toupper(portfolio[portfolio != "" & !startsWith(portfolio, "#")]))

stock_symbol <- "AAPL"          # default stock when the app opens
start_date   <- "2025-12-01"    # default date range (one year, same as A02/A05)
end_date     <- "2026-11-30"

# 1d. Fetch historical stock data, with error handling --------------------------
# Returns a list: data (xts with Open, High, Low, Close, Volume, Adjusted),
# source (which source was used), note (message for the user) and dropped
# (how many rows had missing values and were removed).
fetch_stock <- function(symbol, from, to, source = c("yahoo", "csv")) {
  source <- match.arg(source)
  from <- as.Date(from); to <- as.Date(to)
  x <- NULL; used <- ""; note <- ""

  if (source == "yahoo") {
    x <- tryCatch(
      suppressWarnings(getSymbols(symbol, src = "yahoo", from = from,
                                  to = to + 1,            # 'to' is not included
                                  auto.assign = FALSE)),
      error = function(e) { note <<- conditionMessage(e); NULL })
    if (!is.null(x) && NROW(x) > 0) used <- "Yahoo Finance (live)"
  }

  if (is.null(x) || NROW(x) == 0) {                      # backup: saved CSV
    csv <- file.path("data", paste0(symbol, ".csv"))
    if (file.exists(csv)) {
      d <- read.csv(csv, stringsAsFactors = FALSE)
      x <- xts(d[, c("Open", "High", "Low", "Close", "Volume", "Adjusted")],
               order.by = as.Date(d$Date))
      x <- x[index(x) >= from & index(x) <= to]
      used <- "saved CSV file (data/)"
      note <- if (source == "yahoo") paste("Yahoo Finance did not answer for", symbol,
                                           "- using the saved CSV file instead.") else ""
    } else {
      return(list(data = NULL, source = "none", dropped = 0,
                  note = paste0("No data for '", symbol, "': Yahoo Finance did not return ",
                                "anything and there is no saved CSV for it. Check the symbol.")))
    }
  }

  colnames(x) <- c("Open", "High", "Low", "Close", "Volume", "Adjusted")
  before  <- NROW(x)
  x       <- na.omit(x)                                   # missing data
  x       <- x[x$High >= x$Low & x$Close > 0]             # obviously broken rows
  list(data = x, source = used, note = note, dropped = before - NROW(x))
}

# Try the default stock once when the app starts (this is the getSymbols()
# call from Step 1 of the instructions). If it fails the app still opens.
stock_data <- tryCatch(fetch_stock(stock_symbol, start_date, end_date)$data,
                       error = function(e) NULL)


# =============================================================================
# STEP 2 - VISUALIZING STOCK DATA
# =============================================================================

# 2a. Time frame filter: daily bars -> weekly or monthly bars (quantmod) --------
to_timeframe <- function(x, time_frame = "Daily") {
  if (time_frame == "Daily") return(x)
  period <- if (time_frame == "Weekly") "weeks" else "months"
  out <- to.period(x[, c("Open", "High", "Low", "Close", "Volume")],
                   period = period, OHLC = TRUE, indexAt = "endof")
  colnames(out) <- c("Open", "High", "Low", "Close", "Volume")
  out
}

# xts -> plain data frame (ggplot2 wants data frames)
xts_to_df <- function(x) {
  data.frame(Date = as.Date(index(x)),
             Open = as.numeric(x$Open), High = as.numeric(x$High),
             Low = as.numeric(x$Low), Close = as.numeric(x$Close),
             Volume = as.numeric(x$Volume))
}

# 2b. Colours used everywhere ---------------------------------------------------
col_up   <- "#26a69a"    # green candle / positive bar
col_down <- "#ef5350"    # red candle / negative bar
col_buy  <- "#1b7f3b"
col_sell <- "#c62828"

# 2c. The price layer for each chart type ----------------------------------------
# pr = data frame of the visible bars with a 'panel' column ("Price")
price_layers <- function(pr, chart_type, bar_w) {
  pr$fillcol <- ifelse(pr$Close >= pr$Open, col_up, col_down)
  switch(chart_type,
    "Candlestick" = list(
      geom_segment(data = pr, aes(x = Date, xend = Date, y = Low, yend = High),
                   colour = "grey30", linewidth = 0.3),
      geom_rect(data = pr, aes(xmin = Date - bar_w, xmax = Date + bar_w,
                               ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                               ), fill = pr$fillcol, colour = "grey25", linewidth = 0.15)),
    "OHLC bars" = list(
      geom_segment(data = pr, aes(x = Date, xend = Date, y = Low, yend = High), colour = pr$fillcol,
                   linewidth = 0.45),
      geom_segment(data = pr, aes(x = Date - bar_w, xend = Date, y = Open, yend = Open), colour = pr$fillcol,
                   linewidth = 0.45),
      geom_segment(data = pr, aes(x = Date, xend = Date + bar_w, y = Close, yend = Close), colour = pr$fillcol,
                   linewidth = 0.45)),
    "Area" = list(
      geom_ribbon(data = pr, aes(x = Date, ymin = min(Low) * 0.98, ymax = Close),
                  fill = "steelblue", alpha = 0.25),
      geom_line(data = pr, aes(x = Date, y = Close), colour = "steelblue4", linewidth = 0.6)),
    # default: line graph
    list(geom_line(data = pr, aes(x = Date, y = Close), colour = "black", linewidth = 0.6))
  )
}


# =============================================================================
# STEP 3 - OVERLAY TECHNICAL INDICATORS
# =============================================================================

# helpers so my A05 functions line up with the dates
pad_front <- function(x, n) c(rep(NA_real_, n - length(x)), x)
safe_sma  <- function(x, k) if (length(x) >= k) pad_front(sma(x, k), length(x)) else rep(NA_real_, length(x))
rolling_stdev <- function(x, k) {
  out <- rep(NA_real_, length(x))
  if (length(x) >= k) for (i in k:length(x)) out[i] <- stdev(x[(i - k + 1):i])
  out
}

# 3a. Calculate all indicators with MY functions (sma, ema, macd, rsi, stdev) ----
# o = list of settings from the sidebar
add_indicators <- function(df, o) {
  p <- df$Close; n <- length(p)
  ma <- function(k) if (o$ma_type == "EMA") ema(p, k) else safe_sma(p, k)
  df$MA_short <- ma(o$ma_short)
  df$MA_long  <- ma(o$ma_long)
  mid         <- safe_sma(p, o$bb_n)                  # Bollinger Bands = SMA +/- k * stdev
  sdv         <- rolling_stdev(p, o$bb_n)
  df$BB_upper <- mid + o$bb_k * sdv
  df$BB_lower <- mid - o$bb_k * sdv
  df$RSI      <- suppressWarnings(rsi(p, o$rsi_n))
  m <- macd(p, o$macd_fast, o$macd_slow, o$macd_signal)
  df$MACD        <- m$macd_line
  df$MACD_signal <- m$signal_line
  df$MACD_hist   <- m$histogram
  df
}

# 3b. Indicator layers. Each one is only added if its box is ticked -----------
indicator_layers <- function(d, o, P, bar_w) {
  layers <- list()
  ind <- o$technical_indicators
  ma_lab <- paste(o$ma_type, c(o$ma_short, o$ma_long))

  if ("Bollinger Bands" %in% ind) {
    bb <- P(d[!is.na(d$BB_upper), ], "Price")
    layers <- c(layers, list(
      geom_ribbon(data = bb, aes(x = Date, ymin = BB_lower, ymax = BB_upper), fill = "grey50", alpha = 0.12),
      geom_line(data = bb, aes(x = Date, y = BB_upper, colour = "Bollinger Bands"), linewidth = 0.35),
      geom_line(data = bb, aes(x = Date, y = BB_lower, colour = "Bollinger Bands"), linewidth = 0.35)))
  }
  if ("Moving Averages" %in% ind) {
    ma <- rbind(data.frame(Date = d$Date, value = d$MA_short, series = ma_lab[1]),
                data.frame(Date = d$Date, value = d$MA_long,  series = ma_lab[2]))
    ma <- P(ma[!is.na(ma$value), ], "Price")
    layers <- c(layers, list(geom_line(data = ma, aes(x = Date, y = value, colour = series), linewidth = 0.7)))
  }
  if ("Volume" %in% ind) {
    v <- P(d, "Volume (millions)")
    v$fillcol <- ifelse(v$Close >= v$Open, col_up, col_down)
    layers <- c(layers, list(geom_col(data = v, aes(x = Date, y = Volume / 1e6), fill = v$fillcol,
                                      width = 2 * bar_w, alpha = 0.8)))
  }
  if ("RSI" %in% ind) {
    r <- P(d[!is.na(d$RSI), ], "RSI")
    lines <- P(data.frame(y = c(o$oversold, 50, o$overbought), lt = c("dashed", "dotted", "dashed")), "RSI")
    layers <- c(layers, list(
      geom_hline(data = lines, aes(yintercept = y), linetype = lines$lt, colour = "grey40", linewidth = 0.4),
      geom_line(data = r, aes(x = Date, y = RSI, colour = paste("RSI", o$rsi_n)), linewidth = 0.6)))
  }
  if ("MACD" %in% ind) {
    m <- P(d, "MACD")
    m$fillcol <- ifelse(m$MACD_hist >= 0, col_up, col_down)
    layers <- c(layers, list(
      geom_col(data = m, aes(x = Date, y = MACD_hist), fill = m$fillcol, width = 2 * bar_w, alpha = 0.6),
      geom_hline(data = P(data.frame(y = 0), "MACD"), aes(yintercept = y), colour = "grey50", linewidth = 0.3),
      geom_line(data = m, aes(x = Date, y = MACD, colour = "MACD line"), linewidth = 0.6),
      geom_line(data = m, aes(x = Date, y = MACD_signal, colour = "MACD signal"), linewidth = 0.6)))
  }
  layers
}

# colour of each indicator line in the legend
series_colours <- function(o) {
  ma_lab <- paste(o$ma_type, c(o$ma_short, o$ma_long))
  setNames(c("#1f77b4", "#ff7f0e", "grey45", "#7b1fa2", "#1565c0", "#ef6c00"),
           c(ma_lab, "Bollinger Bands", paste("RSI", o$rsi_n), "MACD line", "MACD signal"))
}


# =============================================================================
# STEP 4 - TRADING RULES AND ANNOTATIONS
# =============================================================================

# 4a. The rules ----------------------------------------------------------------
# Every bar gets "Buy", "Sell" or "Hold" (Hold = no new signal, keep doing what
# you were doing). All crossings use my crossover() / crossunder() from A05.
#
#  "ma"   Moving average crossover (the rule from the instructions):
#         Buy  when the short MA crosses above the long MA
#         Sell when the short MA crosses below the long MA
#  "macd" MACD crossover with an RSI filter:
#         Buy  when MACD crosses above its signal line AND RSI < overbought
#         Sell when MACD crosses below its signal line OR RSI goes above overbought
#  "rsi"  RSI reversal:
#         Buy  when RSI comes back up through the oversold level
#         Sell when RSI comes back down through the overbought level
#
# warm_up: no signals for the first bars of the data, because the moving
# averages / MACD are not settled yet (my ema() starts from the first price -
# this is the problem I found in A05).
trading_signals <- function(d, o) {
  n <- nrow(d)
  if (o$rule == "ma") {
    buy  <- crossover(d$MA_short, d$MA_long) == "Up"
    sell <- crossunder(d$MA_short, d$MA_long) == "True"
  } else if (o$rule == "macd") {
    cross <- crossover(d$MACD, d$MACD_signal)
    buy   <- cross == "Up" & !is.na(d$RSI) & d$RSI < o$overbought
    sell  <- cross == "Down" | crossover(d$RSI, rep(o$overbought, n)) == "Up"
  } else {
    buy  <- crossover(d$RSI, rep(o$oversold, n)) == "Up"
    sell <- crossover(d$RSI, rep(o$overbought, n)) == "Down"
  }
  warm_up <- max(o$ma_long, o$macd_slow + o$macd_signal, o$rsi_n)
  ready   <- seq_len(n) > warm_up
  signal  <- rep("Hold", n)
  signal[buy & ready]          <- "Buy"
  signal[sell & ready & !buy]  <- "Sell"
  signal
}

# 4b. Position: in the market after a Buy, out after a Sell -------------------
position_from_signals <- function(signal) {
  pos <- logical(length(signal)); inside <- FALSE
  for (i in seq_along(signal)) {
    if (signal[i] == "Buy")  inside <- TRUE
    if (signal[i] == "Sell") inside <- FALSE
    pos[i] <- inside
  }
  pos
}

# 4c. What the rule would have done (long only, no fees) - rough check only --
rule_return <- function(d) {
  growth <- 1; inside <- FALSE; trades <- 0
  for (i in seq_len(nrow(d))) {
    if (!inside && d$Signal[i] == "Buy")  { buy_price <- d$Close[i]; inside <- TRUE }
    else if (inside && d$Signal[i] == "Sell") {
      growth <- growth * d$Close[i] / buy_price; inside <- FALSE; trades <- trades + 1 }
  }
  if (inside) { growth <- growth * d$Close[nrow(d)] / buy_price; trades <- trades + 1 }
  c(trades = trades, rule_pct = round(100 * (growth - 1), 2),
    hold_pct = round(100 * (d$Close[nrow(d)] / d$Close[1] - 1), 2))
}

# 4d. Annotation layers: shaded "in the market" areas, BUY / SELL labels on the
#     signal bars and (optional) a B / S / H letter under every bar -----------
signal_layers <- function(d, o, P) {
  layers <- list()
  rng <- diff(range(c(d$Low, d$High))); off <- 0.05 * rng
  if (o$chart_type %in% c("Line", "Area")) { d$Low <- d$Close; d$High <- d$Close }   # markers next to the line

  if (isTRUE(o$shade) && any(d$InMarket)) {           # shade where we hold the stock
    r <- rle(d$InMarket); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
    runs <- data.frame(start = d$Date[starts[r$values]], end = d$Date[ends[r$values]])
    layers <- c(layers, list(geom_rect(data = P(runs, "Price"),
      aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf), fill = col_buy, alpha = 0.07)))
  }
  if (isTRUE(o$label_bars)) {                         # letter under every bar
    lb <- P(d, "Price")
    lb$txt <- substr(lb$Signal, 1, 1)
    lb$col <- ifelse(lb$Signal == "Buy", col_buy, ifelse(lb$Signal == "Sell", col_sell, "grey55"))
    layers <- c(layers, list(geom_text(data = lb, aes(x = Date, y = Low - off * 0.45, label = txt), colour = lb$col,
                                       size = 2.3, fontface = "bold")))
  }
  ev <- d[d$Signal != "Hold", ]
  if (nrow(ev) > 0) {                                 # BUY / SELL markers + labels
    ev$y     <- ifelse(ev$Signal == "Buy", ev$Low - off, ev$High + off)
    ev$ylab  <- ifelse(ev$Signal == "Buy", ev$Low - 2.1 * off, ev$High + 2.1 * off)
    ev$shape <- ifelse(ev$Signal == "Buy", 24, 25)
    ev$col   <- ifelse(ev$Signal == "Buy", col_buy, col_sell)
    ev$txt   <- paste0(toupper(ev$Signal), "\n", format(round(ev$Close, 2), nsmall = 2))
    ev <- P(ev, "Price")
    layers <- c(layers, list(
      geom_point(data = ev, aes(x = Date, y = y), shape = ev$shape, fill = ev$col, colour = "white", size = 3.2),
      geom_label(data = ev, aes(x = Date, y = ylab, label = txt), fill = ev$col, colour = "white",
                 size = 2.7, fontface = "bold", linewidth = 0, lineheight = 0.85)))
  }
  layers
}


# =============================================================================
# PUTTING THE CHART TOGETHER (Steps 2 + 3 + 4 on one chart)
# =============================================================================
# One ggplot with stacked panels (Price / Volume / RSI / MACD) that share the
# same date axis. Each layer has a 'panel' column and facet_grid() puts it in
# the right panel, so the indicators are real extra layers on the same chart.
panel_weights <- c("Price" = 3, "Volume (millions)" = 0.8, "RSI" = 1, "MACD" = 1.2)

build_chart <- function(d, o, symbol, source_used) {
  panels <- c("Price", intersect(c("Volume (millions)", "RSI", "MACD"),
                                 c(if ("Volume" %in% o$technical_indicators) "Volume (millions)",
                                   intersect(c("RSI", "MACD"), o$technical_indicators))))
  P <- function(df, name) { df$panel <- factor(rep(name, nrow(df)), levels = panels); df }
  step  <- if (nrow(d) > 1) as.numeric(median(diff(d$Date))) else 1
  bar_w <- step * 0.35                                  # half the width of a candle

  pr <- P(d, "Price")
  rule_name <- c(ma = "Moving average crossover", macd = "MACD crossover + RSI filter",
                 rsi = "RSI overbought / oversold")[[o$rule]]

  p <- ggplot()
  sl <- signal_layers(d, o, P)
  shade <- if (isTRUE(o$shade) && any(d$InMarket)) sl[1] else list()
  rest  <- if (length(shade)) sl[-1] else sl
  p <- p + shade +                                     # background first
    price_layers(pr, o$chart_type, bar_w) +            # Step 2: price
    indicator_layers(d, o, P, bar_w)                   # Step 3: indicators
  if (isTRUE(o$show_signals)) p <- p + rest            # Step 4: annotations

  p <- p + facet_grid(panel ~ ., scales = "free_y", switch = "y") +
    (if (any(c("Moving Averages", "Bollinger Bands", "RSI", "MACD") %in% o$technical_indicators))
       scale_colour_manual(values = series_colours(o), name = NULL)) +
    scale_x_date(expand = expansion(mult = 0.015)) +
    labs(x = NULL, y = NULL,
         title = paste0(symbol, "  |  ", o$chart_type, "  |  ", o$time_frame, " bars  |  ",
                        format(min(d$Date)), " to ", format(max(d$Date))),
         subtitle = paste0("Trading rule: ", rule_name, "   |   data: ", source_used)) +
    theme_bw(base_size = 13) +
    theme(legend.position = "top", legend.justification = "left",
          strip.placement = "outside", strip.background = element_blank(),
          strip.text.y.left = element_text(angle = 90, face = "bold"),
          panel.grid.minor = element_blank(),
          plot.title = element_text(face = "bold"),
          plot.subtitle = element_text(colour = "grey35"))
  list(plot = p, panels = panels)
}

# draw the chart with a bigger price panel (gtable trick: change the panel heights)
draw_chart <- function(ch) {
  g <- ggplotGrob(ch$plot)
  idx  <- grepl("^panel", g$layout$name)
  rows <- sort(unique(g$layout$t[idx]))
  w <- panel_weights[ch$panels]; w[is.na(w)] <- 1
  if (length(rows) == length(w)) g$heights[rows] <- grid::unit(w, "null")
  grid::grid.newpage(); grid::grid.draw(g)
}

# the whole pipeline for one stock: fetch -> time frame -> indicators -> signals
analyse_stock <- function(symbol, o) {
  from <- as.Date(o$date_range[1]); to <- as.Date(o$date_range[2])
  # fetch extra history before the start so the indicators are ready on day 1
  days_per_bar <- c(Daily = 1.5, Weekly = 7.3, Monthly = 31)[[o$time_frame]]
  warm <- max(o$ma_long, o$macd_slow + o$macd_signal, o$rsi_n, o$bb_n) + 10
  f <- fetch_stock(symbol, from - ceiling(warm * days_per_bar), to, o$data_source)
  if (is.null(f$data) || NROW(f$data) == 0) return(list(ok = FALSE, note = f$note))

  d <- xts_to_df(to_timeframe(f$data, o$time_frame))
  d <- add_indicators(d, o)
  d$Signal <- trading_signals(d, o)
  d <- d[d$Date >= from & d$Date <= to, ]               # now cut to the chosen range
  d$Signal[1] <- "Hold"                                 # no signal on the very first bar
  d$InMarket <- position_from_signals(d$Signal)
  list(ok = nrow(d) >= 2, data = d, source = f$source, note = f$note, dropped = f$dropped,
       fetched = NROW(f$data), symbol = symbol)
}


# =============================================================================
# SHINY APP - UI
# =============================================================================
ui <- function(request) {
  fluidPage(
    theme = bslib::bs_theme(version = 5, bootswatch = "flatly"),
    tags$head(tags$style(HTML("
      .well { padding: 12px 14px; }
      .well h5 { margin-top: 14px; font-weight: 700; color: #2c3e50; }
      .signal-box { padding: 10px 14px; border-radius: 6px; margin: 6px 0 10px 0; font-size: 15px; }
      .sig-Buy  { background: #e8f5e9; border-left: 6px solid #1b7f3b; }
      .sig-Sell { background: #ffebee; border-left: 6px solid #c62828; }
      .sig-Hold { background: #f4f6f7; border-left: 6px solid #7f8c8d; }
      .note { color: #b26a00; font-size: 13px; }
    "))),
    titlePanel("Portfolio Dashboard - Technical Analysis (BDA400 A06)",
               windowTitle = "Portfolio Dashboard"),

    sidebarLayout(
      sidebarPanel(width = 3,
        # ---- Step 1: data -----------------------------------------------------
        h5("1. Stock and data"),
        selectInput("symbol", "Stock from my portfolio:", choices = portfolio, selected = stock_symbol),
        textInput("custom_symbol", "...or type any Yahoo symbol:", placeholder = "e.g. NVDA"),
        radioButtons("data_source", "Data source:",
                     choices = c("Yahoo Finance (live)" = "yahoo", "Saved CSV files (offline)" = "csv"),
                     selected = "yahoo"),
        actionButton("refresh", "Reload data", icon = icon("rotate"), class = "btn-sm"),

        # ---- Step 2: what to show -----------------------------------------------
        h5("2. Chart"),
        dateRangeInput("date_range", "Select Date Range:", start = start_date, end = end_date,
                       max = Sys.Date()),
        selectInput("time_frame", "Select Time Frame:", choices = c("Daily", "Weekly", "Monthly")),
        radioButtons("chart_type", "Chart type:", inline = TRUE,
                     choices = c("Candlestick", "Line", "Area", "OHLC bars")),

        # ---- Step 3: indicators (on / off) --------------------------------------
        h5("3. Indicators (tick to overlay)"),
        checkboxGroupInput("technical_indicators", NULL,
                           choices = c("Moving Averages", "Bollinger Bands", "Volume", "RSI", "MACD"),
                           selected = c("Moving Averages", "RSI", "MACD")),
        fluidRow(
          column(4, selectInput("ma_type", "MA type", c("SMA", "EMA"))),
          column(4, numericInput("ma_short", "Short MA", 20, min = 2, max = 100)),
          column(4, numericInput("ma_long", "Long MA", 50, min = 5, max = 250))),
        fluidRow(
          column(4, numericInput("rsi_n", "RSI period", 14, min = 2, max = 50)),
          column(4, numericInput("oversold", "Oversold", 30, min = 5, max = 50)),
          column(4, numericInput("overbought", "Overbought", 70, min = 50, max = 95))),
        fluidRow(
          column(4, numericInput("macd_fast", "MACD fast", 12, min = 2, max = 50)),
          column(4, numericInput("macd_slow", "MACD slow", 26, min = 5, max = 100)),
          column(4, numericInput("macd_signal", "Signal", 9, min = 2, max = 50))),
        fluidRow(
          column(6, numericInput("bb_n", "Bollinger period", 20, min = 5, max = 100)),
          column(6, numericInput("bb_k", "Bollinger width (sd)", 2, min = 0.5, max = 4, step = 0.5))),

        # ---- Step 4: trading rule ------------------------------------------------
        h5("4. Trading rule"),
        selectInput("rule", NULL,
                    choices = c("Moving average crossover" = "ma",
                                "MACD crossover + RSI filter" = "macd",
                                "RSI overbought / oversold" = "rsi")),
        checkboxInput("show_signals", "Show BUY / SELL on the chart", TRUE),
        checkboxInput("shade", "Shade the bars where I hold the stock", TRUE),
        checkboxInput("label_bars", "Label every bar (B = Buy, S = Sell, H = Hold)", FALSE),
        hr(),
        bookmarkButton(label = "Save this view as a link")
      ),

      mainPanel(width = 9,
        tabsetPanel(id = "tabs",
          tabPanel("Chart",
                   uiOutput("signal_box"),
                   uiOutput("notes"),
                   plotOutput("stock_chart", height = "780px")),
          tabPanel("Signals",
                   br(), uiOutput("rule_text"),
                   h5("Buy and sell signals in the selected range"),
                   tableOutput("signal_table")),
          tabPanel("Portfolio",
                   br(), p("All stocks in portfolio.txt with the same date range, time frame, indicators and rule."),
                   tableOutput("portfolio_table"),
                   plotOutput("portfolio_chart", height = "420px")),
          tabPanel("Data",
                   br(), verbatimTextOutput("data_info"),
                   h5("Last 15 bars with the indicators and the signal"),
                   tableOutput("data_table"))
        )
      )
    )
  )
}


# =============================================================================
# SHINY APP - SERVER
# =============================================================================
server <- function(input, output, session) {

  # all sidebar settings in one list, checked before using them
  opts <- reactive({
    validate(
      need(length(input$date_range) == 2 && !anyNA(input$date_range), "Pick a start and an end date."),
      need(input$date_range[1] < input$date_range[2], "The start date has to be before the end date."),
      need(isTRUE(input$ma_short < input$ma_long), "The short MA has to be shorter than the long MA."),
      need(isTRUE(input$macd_fast < input$macd_slow), "MACD fast has to be smaller than MACD slow."),
      need(isTRUE(input$oversold < input$overbought), "Oversold has to be below overbought."),
      need(all(!is.na(c(input$rsi_n, input$macd_signal, input$bb_n, input$bb_k))), "Fill in all the indicator settings.")
    )
    list(date_range = input$date_range, time_frame = input$time_frame, chart_type = input$chart_type,
         data_source = input$data_source, technical_indicators = input$technical_indicators,
         ma_type = input$ma_type, ma_short = input$ma_short, ma_long = input$ma_long,
         rsi_n = input$rsi_n, oversold = input$oversold, overbought = input$overbought,
         macd_fast = input$macd_fast, macd_slow = input$macd_slow, macd_signal = input$macd_signal,
         bb_n = input$bb_n, bb_k = input$bb_k, rule = input$rule,
         show_signals = input$show_signals, shade = input$shade, label_bars = input$label_bars)
  })

  # wait until the user stops typing (1 s) before asking Yahoo for the symbol
  current_symbol <- debounce(reactive({
    s <- toupper(trimws(input$custom_symbol))
    if (nzchar(s)) s else input$symbol
  }), 1000)

  # Step 1 + 2 + 3 + 4 for the selected stock (re-runs when anything changes)
  result <- reactive({
    input$refresh
    o <- opts()
    r <- withProgress(message = paste("Getting", current_symbol()), value = 0.5,
                      analyse_stock(current_symbol(), o))
    validate(need(!is.null(r$data), r$note))      # bad symbol / no data at all
    validate(need(isTRUE(r$ok), "Not enough bars in this date range - pick a longer range or a smaller time frame."))
    if (nzchar(r$note)) showNotification(r$note, type = "warning", duration = 8)
    r
  })

  # ---- Chart tab ------------------------------------------------------------
  output$stock_chart <- renderPlot({
    r <- result()
    draw_chart(build_chart(r$data, opts(), r$symbol, r$source))
  }, res = 96)

  # the boxes above the chart stay empty when there is an error, so the error
  # message is only shown once (in the chart area)
  result_or_null <- function() tryCatch(result(), error = function(e) NULL)

  output$signal_box <- renderUI({
    r <- result_or_null(); if (is.null(r)) return(NULL)
    d <- r$data; last <- d[nrow(d), ]
    ev <- d[d$Signal != "Hold", ]
    since <- if (nrow(ev)) paste0(" Last signal: <b>", toupper(ev$Signal[nrow(ev)]), "</b> on ",
                                  format(ev$Date[nrow(ev)]), " at ", sprintf("%.2f", ev$Close[nrow(ev)]), ".") else
                           " No buy or sell signal in this range."
    div(class = paste("signal-box", paste0("sig-", last$Signal)),
        HTML(paste0("<b>", r$symbol, "</b> on ", format(last$Date), " (close ", sprintf("%.2f", last$Close),
                    "): <b>", toupper(last$Signal), "</b> - ",
                    if (last$InMarket) "holding the stock." else "not holding the stock.", since)))
  })

  output$notes <- renderUI({
    r <- result_or_null(); if (is.null(r)) return(NULL)
    msgs <- c(if (nzchar(r$note)) r$note,
              if (r$dropped > 0) paste(r$dropped, "rows with missing values were removed."),
              if (opts()$time_frame != "Daily") "The last weekly / monthly bar can be incomplete (it ends on the last date in the range).")
    if (length(msgs)) div(class = "note", HTML(paste(msgs, collapse = "<br>")))
  })

  # ---- Signals tab ----------------------------------------------------------
  output$rule_text <- renderUI({
    o <- opts(); ma <- paste(o$ma_type, c(o$ma_short, o$ma_long))
    txt <- switch(o$rule,
      ma   = paste0("<b>Moving average crossover:</b> BUY when ", ma[1], " crosses above ", ma[2],
                    ", SELL when it crosses below. Otherwise HOLD."),
      macd = paste0("<b>MACD crossover + RSI filter:</b> BUY when the MACD line (", o$macd_fast, ", ", o$macd_slow,
                    ") crosses above its ", o$macd_signal, "-bar signal line and RSI is below ", o$overbought,
                    ". SELL when MACD crosses below the signal line or RSI goes above ", o$overbought, "."),
      rsi  = paste0("<b>RSI overbought / oversold:</b> BUY when RSI ", o$rsi_n, " comes back up through ", o$oversold,
                    ", SELL when it comes back down through ", o$overbought, "."))
    res <- rule_return(result()$data)
    HTML(paste0(txt, "<br>In this range the rule made <b>", res[["trades"]], "</b> round trip(s) for <b>",
                sprintf("%+.2f%%", res[["rule_pct"]]), "</b>, buy &amp; hold was <b>",
                sprintf("%+.2f%%", res[["hold_pct"]]), "</b> (no fees - just a rough check, not investment advice)."))
  })

  output$signal_table <- renderTable({
    d <- result()$data; ev <- d[d$Signal != "Hold", ]
    validate(need(nrow(ev) > 0, "No buy or sell signals in this range."))
    data.frame(Date = format(ev$Date), Signal = toupper(ev$Signal), Close = sprintf("%.2f", ev$Close),
               `Short MA` = sprintf("%.2f", ev$MA_short), `Long MA` = sprintf("%.2f", ev$MA_long),
               RSI = sprintf("%.1f", ev$RSI), `MACD - signal` = sprintf("%.3f", ev$MACD - ev$MACD_signal),
               check.names = FALSE)
  }, striped = TRUE, hover = TRUE)

  # ---- Portfolio tab --------------------------------------------------------
  portfolio_results <- reactive({
    input$refresh
    o <- opts()
    withProgress(message = "Loading the portfolio", value = 0, {
      lapply(setNames(portfolio, portfolio), function(s) {
        incProgress(1 / length(portfolio), detail = s)
        analyse_stock(s, o)
      })
    })
  })

  output$portfolio_table <- renderTable({
    res <- Filter(function(r) isTRUE(r$ok), portfolio_results())
    validate(need(length(res) > 0, "No portfolio data."))
    do.call(rbind, lapply(res, function(r) {
      d <- r$data; ev <- d[d$Signal != "Hold", ]; rr <- rule_return(d)
      data.frame(Stock = r$symbol, `Last close` = sprintf("%.2f", d$Close[nrow(d)]),
                 `Change %` = sprintf("%+.2f", rr[["hold_pct"]]),
                 `Signal today` = toupper(d$Signal[nrow(d)]),
                 `Last signal` = if (nrow(ev)) paste(toupper(ev$Signal[nrow(ev)]), format(ev$Date[nrow(ev)])) else "-",
                 Position = if (d$InMarket[nrow(d)]) "holding" else "out",
                 `Rule trades` = as.integer(rr[["trades"]]), `Rule %` = sprintf("%+.2f", rr[["rule_pct"]]),
                 RSI = sprintf("%.1f", d$RSI[nrow(d)]), Source = r$source, check.names = FALSE)
    }))
  }, striped = TRUE, hover = TRUE)

  output$portfolio_chart <- renderPlot({
    res <- Filter(function(r) isTRUE(r$ok), portfolio_results())
    validate(need(length(res) > 0, "No portfolio data."))
    perf <- do.call(rbind, lapply(res, function(r)
      data.frame(Date = r$data$Date, Stock = r$symbol, Value = 100 * r$data$Close / r$data$Close[1])))
    ggplot(perf, aes(Date, Value, colour = Stock)) +
      geom_hline(yintercept = 100, colour = "grey50", linetype = "dashed") +
      geom_line(linewidth = 0.8) +
      labs(title = "Portfolio performance (each stock starts at 100)", x = NULL, y = "Value") +
      theme_bw(base_size = 13) + theme(legend.position = "top", plot.title = element_text(face = "bold"))
  }, res = 96)

  # ---- Data tab -------------------------------------------------------------
  output$data_info <- renderText({
    r <- result(); d <- r$data
    paste0("Symbol:        ", r$symbol, "\n",
           "Data source:   ", r$source, "\n",
           "Rows fetched:  ", r$fetched, " daily rows (includes extra history before the start date for the indicators)\n",
           "Rows removed:  ", r$dropped, " (missing or broken values)\n",
           "Bars shown:    ", nrow(d), " ", tolower(opts()$time_frame), " bars, ", format(min(d$Date)), " to ", format(max(d$Date)), "\n",
           "Signals:       ", sum(d$Signal == "Buy"), " buy, ", sum(d$Signal == "Sell"), " sell, ",
           sum(d$Signal == "Hold"), " hold")
  })

  output$data_table <- renderTable({
    d <- tail(result()$data, 15)
    out <- data.frame(Date = format(d$Date))
    for (k in c("Open", "High", "Low", "Close", "MA_short", "MA_long", "RSI", "MACD", "MACD_signal"))
      out[[k]] <- sprintf("%.2f", d[[k]])
    out$Volume <- format(d$Volume, big.mark = ",")
    out$Signal <- d$Signal
    out
  }, striped = TRUE)
}

enableBookmarking(store = "url")
shinyApp(ui, server)
