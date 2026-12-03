# test_indicators.R - tests for all 9 indicator functions
# BDA400 Assignment 5 - Dinesh Samanthipudi Chinnikrishnan
#
# Run from the A05 folder:   source("test_indicators.R")
#
# What it does for each function:
#   1. runs the example from the assignment instructions and prints the result
#   2. checks the result against numbers I worked out by hand (stopifnot)
#   3. where R or the TTR package has the same indicator, compares against it
#      (TTR / sd() / lm() are ONLY used here for checking - none of my
#      indicator files use them)
#   4. tries a few edge cases / bad inputs
# The script stops at the first check that fails. If you see
# "ALL TESTS PASSED" at the end, everything matched.

for (f in c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R", "rsi.R",
            "stoch_rsi.R", "crossover.R", "crossunder.R")) source(f)

near   <- function(a, b, tol = 1e-6) isTRUE(all.equal(a, b, tolerance = tol))
err_of <- function(expr) tryCatch({ expr; "no error" }, error = function(e) conditionMessage(e))
has_ttr <- requireNamespace("TTR", quietly = TRUE)
line <- function(t) cat("\n==========", t, "==========\n")

x9 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)   # sample data used in the instructions

# ---------------------------------------------------------------------------
line("1. sma()")
r <- sma(x9, period = 3); print(round(r, 4))
# by hand: (10+12+15)/3 = 12.3333, (12+15+20)/3 = 15.6667, ..., (25+24+21)/3 = 23.3333
stopifnot(length(r) == 7, near(r[1], 37 / 3), near(r[2], 47 / 3), near(r[7], 70 / 3))
cat("period = 1 gives the data back:", identical(sma(x9, 1), x9), "\n")
cat("period > length:", err_of(sma(1:3, 5)), "\n")
if (has_ttr) {
  ttr <- as.numeric(na.omit(TTR::SMA(x9, 3)))
  cat("same as TTR::SMA (NA rows dropped):", near(r, ttr), "\n"); stopifnot(near(r, ttr))
}

# ---------------------------------------------------------------------------
line("2. ema()")
r <- ema(x9, period = 3); print(round(r, 4))
# multiplier = 2/(3+1) = 0.5
# by hand: 10, (12-10)*0.5+10 = 11, (15-11)*0.5+11 = 13, (20-13)*0.5+13 = 16.5
stopifnot(length(r) == 9, near(r[1:4], c(10, 11, 13, 16.5)))
cat("constant data stays constant:", all(ema(rep(7, 5), 3) == 7), "\n")
if (has_ttr) {
  set.seed(1); long <- cumsum(rnorm(300)) + 100
  d <- abs(ema(long, 20) - TTR::EMA(long, 20))
  cat("vs TTR::EMA on 300 random-walk points (TTR seeds with an SMA):\n")
  cat("  difference at point 20:", signif(d[20], 3), " at point 300:", signif(d[300], 3), "\n")
  stopifnot(d[300] < 1e-3)   # the different starting value fades away
}

# ---------------------------------------------------------------------------
line("3. macd()")
p7 <- c(100, 105, 110, 115, 120, 125, 130)
r <- macd(p7, short_period = 3, long_period = 5, signal_period = 2); print(lapply(r, round, 4))
# check: line = ema3 - ema5, signal = ema of line, histogram = line - signal
stopifnot(near(r$macd_line, ema(p7, 3) - ema(p7, 5)),
          near(r$signal_line, ema(r$macd_line, 2)),
          near(r$histogram, r$macd_line - r$signal_line),
          r$macd_line[1] == 0, all(r$macd_line[-1] > 0))   # rising prices -> positive MACD
cat("short >= long:", err_of(macd(p7, 5, 3, 2)), "\n")

# ---------------------------------------------------------------------------
line("4. stdev()")
r <- stdev(x9); print(r)
# by hand: mean = 167/9 = 18.5556, sum of squares = 3319,
#          sum of squared differences = 3319 - 167^2/9 = 1982/9 = 220.2222
#          variance = 220.2222/9 = 24.4691, sd = 4.9466
stopifnot(near(sum((x9 - mean(x9))^2), 1982 / 9), near(r, sqrt(1982 / 81)))
n <- length(x9)
cat("R's sd() (divides by n-1):", sd(x9), "\n")
cat("stdev * sqrt(n/(n-1))     :", r * sqrt(n / (n - 1)), "\n")
stopifnot(near(r * sqrt(n / (n - 1)), sd(x9)))
cat("single value -> 0:", stdev(5), "\n")

# ---------------------------------------------------------------------------
line("5. linreg()")
src <- c(2, 4, 6, 8, 10, 12, 14, 16, 18, 20)   # perfect line y = 2x
r <- linreg(src, regressionLength = 5, regressionOffset = 0); print(r)
# pseudocode: start = 10-5+0 = 5, end = 10 -> points 10,12,...,20 (6 points)
# x = 1..6, y = 10..20 step 2 -> slope 2, intercept 8
stopifnot(near(r$slope, 2), near(r$intercept, 8), length(r$predicted_values) == 6)
r2 <- linreg(src, 5, 2)
cat("offset 2 -> uses points 7..8:", r2$predicted_values, " slope:", r2$slope, "\n")
set.seed(2); noisy <- 50 + 0.8 * (1:40) + rnorm(40, sd = 3)
r3 <- linreg(noisy, 20, 0)
fit <- lm(y ~ x, data = data.frame(x = 1:21, y = noisy[20:40]))   # same 21 points
cat("noisy data - mine: slope", round(r3$slope, 5), "intercept", round(r3$intercept, 5), "\n")
cat("             lm(): slope", round(unname(coef(fit)[2]), 5), "intercept", round(unname(coef(fit)[1]), 5), "\n")
stopifnot(near(r3$slope, unname(coef(fit)[2])), near(r3$intercept, unname(coef(fit)[1])))
cat("length > n:", err_of(linreg(src, 20, 0)), "\n")
cat("offset >= length:", err_of(linreg(src, 5, 5)), "\n")

# ---------------------------------------------------------------------------
line("6. rsi()")
x10 <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
r <- rsi(x10, period = 5); print(round(r, 4))
# by hand: diffs 5,-2,7,-3,-3,9,2,5,-3
#   first 5 gains 5,0,7,0,0 -> avg 2.4 ; losses 0,2,0,3,3 -> avg 1.6
#   i = 6: avg_gain = (2.4*4 + 0)/5 = 1.92, avg_loss = (1.6*4 + 3)/5 = 1.88
#          RS = 1.0213, RSI = 50.5263
stopifnot(all(is.na(r[1:5])), near(r[6], 100 - 100 / (1 + 1.92 / 1.88)),
          all(r[6:10] >= 0 & r[6:10] <= 100))
cat("only going up -> RSI 100:", tail(rsi(1:20, 5), 1), "\n")
cat("only going down -> RSI 0:", tail(rsi(20:1, 5), 1), "\n")
cat("flat price -> RSI 50:", tail(rsi(rep(3, 10), 5), 1), "\n")
if (has_ttr) {
  set.seed(3); px <- cumsum(rnorm(300)) + 200
  d <- abs(rsi(px, 14) - TTR::RSI(px, 14))
  cat("vs TTR::RSI on 300 points: max diff at points 15-30:", round(max(d[15:30], na.rm = TRUE), 3),
      " at points 200-300:", signif(max(d[200:300]), 3), "\n")
  stopifnot(max(d[200:300]) < 1e-3)
}

# ---------------------------------------------------------------------------
line("7. stoch_rsi()")
cat("example from the instructions (10 prices, period 14):\n")
r <- withCallingHandlers(stoch_rsi(x10, period = 14, k_period = 3, d_period = 3),
                         warning = function(w) { cat("  warning:", conditionMessage(w), "\n"); invokeRestart("muffleWarning") })
print(r)
cat("same data with period 5 (so RSI actually exists):\n")
r <- stoch_rsi(x10, period = 5, k_period = 3, d_period = 3); print(lapply(r, round, 4))
rv <- rsi(x10, 5); kv <- (rv - min(rv, na.rm = TRUE)) / (max(rv, na.rm = TRUE) - min(rv, na.rm = TRUE))
stopifnot(length(r$k_line) == 8, length(r$d_line) == 6,
          near(r$k_line[6:8], c(mean(kv[6:8]), mean(kv[7:9]), mean(kv[8:10]))),
          all(r$k_line >= 0 & r$k_line <= 1, na.rm = TRUE))

# ---------------------------------------------------------------------------
line("8. crossover()")
a <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
b <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
r <- crossover(a, b); print(r)
# a is below b until point 4 (20 > 18 while 15 <= 22) -> "Up" at 4 only
stopifnot(identical(r, c("None", "None", "None", "Up", rep("None", 5))))
r2 <- crossover(b, a); print(r2)       # swap them -> b crosses down at 4
stopifnot(r2[4] == "Down", sum(r2 != "None") == 1)
cat("as TRUE/FALSE:", crossover(a, b) == "Up", "\n")
cat("with NA at the start:", crossover(c(NA, 1, 3), c(2, 2, 2)), "\n")
cat("different lengths:", err_of(crossover(1:3, 1:4)), "\n")

# ---------------------------------------------------------------------------
line("9. crossunder()")
r <- crossunder(a, b); print(r)
stopifnot(identical(r, c("None", rep("False", 8))))
r2 <- crossunder(b, a); print(r2)      # b goes under a at point 4
stopifnot(r2[4] == "True", sum(r2 == "True") == 1)
cat("touching then going under (5,5 -> 4,5):", crossunder(c(5, 5, 4), c(6, 5, 5)), "\n")
cat("different lengths:", err_of(crossunder(1:3, 1:4)), "\n")

cat("\nALL TESTS PASSED\n")
