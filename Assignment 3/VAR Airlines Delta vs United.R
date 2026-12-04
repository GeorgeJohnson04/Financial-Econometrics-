# =============================================================================
#  VAR MODEL: AIRLINE STOCK RETURNS
#  Stocks: Delta Air Lines (DAL) and United Airlines (UAL)
#
#  Hypothesis: DAL and UAL share overlapping hub networks, correlated fuel
#  costs, and similar passenger demand cycles, suggesting return innovations
#  in one carrier may Granger-cause movements in the other.
#
#  Pipeline:
#    1.  Download adjusted closing prices via quantmod
#    2.  Plot price series (dual-axis) and return series
#    3.  Compute log-returns; verify stationarity with ADF tests
#    4.  Select optimal VAR lag via information criteria (VARselect)
#    5.  Estimate VAR(p) model and inspect coefficients
#    6.  Test Granger causality in both directions
#    7.  Examine impulse response functions (IRF)
#    8.  Decompose forecast-error variance (FEVD)
# =============================================================================

# ── 0. Packages ───────────────────────────────────────────────────────────────
library(vars)       # VAR estimation, IRF, FEVD, Granger tests
library(quantmod)   # Stock data retrieval
library(tseries)    # ADF unit root test

# ── Helper: print a section banner ────────────────────────────────────────────
banner <- function(title) {
  line <- paste(rep("─", 70), collapse = "")
  cat("\n", line, "\n  ", title, "\n", line, "\n", sep = "")
}

# =============================================================================
#  1. DATA ACQUISITION
# =============================================================================
banner("1. DOWNLOADING PRICE DATA  (DAL & UAL, 2005-01-01 onward)")

# DAL re-listed after bankruptcy in 2007; 2005 start captures full history
getSymbols("DAL", from = "2005-01-01", auto.assign = TRUE)
getSymbols("UAL", from = "2005-01-01", auto.assign = TRUE)

DAL_prices <- Ad(DAL)
UAL_prices <- Ad(UAL)

# Align to common trading dates (inner join)
prices <- merge(DAL_prices, UAL_prices, join = "inner")
colnames(prices) <- c("DAL", "UAL")
prices <- na.omit(prices)

cat("Common date range:", format(start(prices)), "to", format(end(prices)), "\n")
cat("Daily observations:", nrow(prices), "\n")

# =============================================================================
#  2. GRAPHICAL INSPECTION — PRICE SERIES
# =============================================================================
banner("2. GRAPHICAL INSPECTION — PRICE SERIES")

# ── 2a. Adjusted closing prices — dual vertical axis ─────────────────────────
# DAL and UAL trade at different absolute price levels across the full sample;
# dual axes ensure neither series is visually compressed.

dal_vec  <- as.numeric(prices[, "DAL"])
ual_vec  <- as.numeric(prices[, "UAL"])
date_vec <- index(prices)

par(mar = c(5, 5, 4, 5))   # extra right margin for second axis label

plot(date_vec, dal_vec,
     type = "l",
     col  = "steelblue",
     lwd  = 1.6,
     axes = FALSE,
     xlab = "Date",
     ylab = "",
     main = "Delta (DAL) and United (UAL): Daily Adjusted Closing Prices")

axis(1, at     = pretty(date_vec),
     labels = format(pretty(date_vec), "%Y"))
axis(2, col      = "steelblue",
     col.axis = "steelblue",
     las      = 1)
mtext("DAL Adjusted Price (USD)", side = 2, line = 3.5,
      col = "steelblue", cex = 1)

par(new = TRUE)
plot(date_vec, ual_vec,
     type = "l",
     col  = "firebrick",
     lwd  = 1.6,
     axes = FALSE,
     xlab = "",
     ylab = "")

axis(4, col      = "firebrick",
     col.axis = "firebrick",
     las      = 1)
mtext("UAL Adjusted Price (USD)", side = 4, line = 3.5,
      col = "firebrick", cex = 1)

legend("topleft",
       legend = c("Delta Air Lines (DAL)", "United Airlines (UAL)"),
       col    = c("steelblue", "firebrick"),
       lwd    = 2,
       bty    = "n")

par(mar = c(5, 4, 4, 2))   # reset margins

# =============================================================================
#  3. LOG-RETURNS
# =============================================================================
banner("3. COMPUTING LOG-RETURNS")

cat("
  ── What is a log-return? ────────────────────────────────────────────────────

  The log-return for a stock over one period is defined as:

        r_t  =  log(P_t)  −  log(P_{t−1})  =  log( P_t / P_{t−1} )

  where P_t is the adjusted closing price on day t and log is the natural
  logarithm.  In code this is computed as diff(log(prices)), which takes
  the first difference of the log-price series.

  ── Why log-returns rather than simple percentage returns? ───────────────────

  The simple (arithmetic) return is:

        R_t  =  ( P_t − P_{t−1} ) / P_{t−1}  =  P_t / P_{t−1}  −  1

  Log-returns are preferred in financial econometrics for several reasons:

  1. TIME ADDITIVITY
     Log-returns aggregate over time by simple addition.  The two-day
     log-return is just r_t + r_{t+1}.  Simple returns do not add this
     way — they must be compounded multiplicatively, which complicates
     multi-period analysis.

  2. SYMMETRY
     A 50% price drop requires a 100% simple return to recover, creating
     an asymmetry that can distort statistical models.  Log-returns treat
     equivalent up and down moves symmetrically: a move from 100 to 50
     gives log(50/100) = −0.693, and the reversal from 50 to 100 gives
     log(100/50) = +0.693.

  3. APPROXIMATE NORMALITY
     For small daily moves (which is typical for individual stocks),
     log-returns are approximately normally distributed.  This makes
     them compatible with standard linear time-series models such as
     VAR, which assume normally distributed innovations.

  4. STATIONARITY
     Stock prices tend to trend upward over time (non-stationary), while
     log-returns fluctuate around a stable mean with roughly constant
     variance — a property called weak stationarity, which is a required
     condition for VAR models.

  ── Are log-returns a reasonable measure of stock returns? ──────────────────

  Yes.  For daily or monthly data, the numerical difference between a
  log-return and a simple percentage return is negligible.  For example:

        Simple return of +5%  →  log(1.05)  =  +4.88%  (log-return)
        Simple return of −5%  →  log(0.95)  =  −5.13%  (log-return)

  The approximation  log(1 + R) ≈ R  holds well for small R.  At daily
  frequencies, where typical moves are well under 5%, the two measures
  are virtually identical in practice.  The statistical advantages of
  log-returns therefore come at essentially no interpretive cost.

  ─────────────────────────────────────────────────────────────────────────────
")

returns <- na.omit(diff(log(prices)))
DAL_ret <- returns[, "DAL"]
UAL_ret <- returns[, "UAL"]

cat(sprintf("  Observations  — DAL: %d  |  UAL: %d\n",
            nrow(DAL_ret), nrow(UAL_ret)))
cat(sprintf("  Annualised vol — DAL: %.1f%%  |  UAL: %.1f%%\n",
            sd(DAL_ret) * sqrt(252) * 100,
            sd(UAL_ret) * sqrt(252) * 100))
cat(sprintf("  Return correlation: %.4f\n",
            cor(as.numeric(DAL_ret), as.numeric(UAL_ret))))

# ── 3a. Daily log-return series ───────────────────────────────────────────────
ret_dates   <- index(returns)
dal_ret_vec <- as.numeric(DAL_ret)
ual_ret_vec <- as.numeric(UAL_ret)

par(mfrow = c(2, 1), mar = c(4, 4, 3, 2))

plot(ret_dates, dal_ret_vec,
     type = "l",
     col  = "steelblue",
     lwd  = 0.8,
     main = "Delta Air Lines (DAL): Daily Log-Returns",
     xlab = "",
     ylab = "Log-Return")
abline(h = 0, lty = 2, col = "grey50")

plot(ret_dates, ual_ret_vec,
     type = "l",
     col  = "firebrick",
     lwd  = 0.8,
     main = "United Airlines (UAL): Daily Log-Returns",
     xlab = "Date",
     ylab = "Log-Return")
abline(h = 0, lty = 2, col = "grey50")

par(mfrow = c(1, 1))

# ── 3b. Overlaid returns ──────────────────────────────────────────────────────
par(mar = c(5, 5, 4, 2))
plot(ret_dates, dal_ret_vec,
     type = "l",
     col  = adjustcolor("steelblue", alpha.f = 0.7),
     lwd  = 0.9,
     main = "DAL vs. UAL: Daily Log-Returns Overlaid",
     xlab = "Date",
     ylab = "Log-Return",
     ylim = range(c(dal_ret_vec, ual_ret_vec), na.rm = TRUE))

lines(ret_dates, ual_ret_vec,
      col = adjustcolor("firebrick", alpha.f = 0.7),
      lwd = 0.9)

abline(h = 0, lty = 2, col = "grey50")

legend("topleft",
       legend = c("Delta (DAL)", "United (UAL)"),
       col    = c("steelblue", "firebrick"),
       lwd    = 2,
       bty    = "n")

# =============================================================================
#  4. STATIONARITY CHECKS  (ADF tests)
# =============================================================================
banner("4. ADF UNIT ROOT TESTS  (H0: series has a unit root)")

run_adf <- function(x, label) {
  result <- adf.test(as.numeric(x), alternative = "stationary")
  cat(sprintf("  %-6s  Dickey–Fuller = %7.4f   p-value = %.4f  %s\n",
              label,
              result$statistic,
              result$p.value,
              ifelse(result$p.value < 0.05, "[Reject H0 → stationary]",
                     "[Fail to reject H0]")))
}

run_adf(DAL_ret, "DAL")
run_adf(UAL_ret, "UAL")

# =============================================================================
#  5. LAG-ORDER SELECTION
# =============================================================================
banner("5. OPTIMAL LAG SELECTION  (VARselect)")

ret_df  <- data.frame(DAL = as.numeric(DAL_ret),
                      UAL = as.numeric(UAL_ret))
lag_sel <- VARselect(ret_df, lag.max = 10, type = "const")

cat("  Information criteria across lags 1–10:\n\n")
print(round(lag_sel$criteria, 4))

# AIC tends to over-parameterise for large N; use SC (BIC) as primary guide
optimal_p <- lag_sel$selection["SC(n)"]
cat(sprintf("\n  >> Selected lag order: p = %d  (Schwarz criterion)\n", optimal_p))

# =============================================================================
#  6. VAR ESTIMATION
# =============================================================================
banner(sprintf("6. VAR(%d) MODEL ESTIMATION", optimal_p))

var_model <- VAR(ret_df, p = optimal_p, type = "const")
print(summary(var_model))

# =============================================================================
#  7. GRANGER CAUSALITY TESTS
# =============================================================================
banner("7. GRANGER CAUSALITY TESTS  (H0: no Granger causation)")

gc_UAL_to_DAL <- causality(var_model, cause = "UAL")
gc_DAL_to_UAL <- causality(var_model, cause = "DAL")

cat("  UAL → DAL (does UAL Granger-cause DAL?):\n")
cat(sprintf("    F-stat = %.4f   p-value = %.4f   %s\n\n",
            gc_UAL_to_DAL$Granger$statistic,
            gc_UAL_to_DAL$Granger$p.value,
            ifelse(gc_UAL_to_DAL$Granger$p.value < 0.05,
                   "[Reject H0 → significant causation]",
                   "[Fail to reject H0 → no significant causation]")))

cat("  DAL → UAL (does DAL Granger-cause UAL?):\n")
cat(sprintf("    F-stat = %.4f   p-value = %.4f   %s\n",
            gc_DAL_to_UAL$Granger$statistic,
            gc_DAL_to_UAL$Granger$p.value,
            ifelse(gc_DAL_to_UAL$Granger$p.value < 0.05,
                   "[Reject H0 → significant causation]",
                   "[Fail to reject H0 → no significant causation]")))

# =============================================================================
#  8. IMPULSE RESPONSE FUNCTIONS
# =============================================================================
banner("8. IMPULSE RESPONSE FUNCTIONS  (10-step horizon, 95% bootstrap CI)")

n_ahead <- 10

# 8a.  UAL shock → DAL response
irf_UAL_DAL <- irf(var_model,
                   impulse  = "UAL",
                   response = "DAL",
                   n.ahead  = n_ahead,
                   ortho    = FALSE,
                   boot     = TRUE,
                   ci       = 0.95,
                   runs     = 500)

plot(irf_UAL_DAL,
     main = "IRF: UAL shock → DAL response",
     ylab = "DAL log-return",
     xlab = "Trading days ahead")

# 8b.  DAL shock → UAL response
irf_DAL_UAL <- irf(var_model,
                   impulse  = "DAL",
                   response = "UAL",
                   n.ahead  = n_ahead,
                   ortho    = FALSE,
                   boot     = TRUE,
                   ci       = 0.95,
                   runs     = 500)

plot(irf_DAL_UAL,
     main = "IRF: DAL shock → UAL response",
     ylab = "UAL log-return",
     xlab = "Trading days ahead")

# =============================================================================
#  9. FORECAST ERROR VARIANCE DECOMPOSITION
# =============================================================================
banner("9. FORECAST ERROR VARIANCE DECOMPOSITION (10-step horizon)")

fevd_result <- fevd(var_model, n.ahead = n_ahead)

cat("\n  DAL return variance explained by (%):\n")
print(round(fevd_result$DAL * 100, 2))

cat("\n  UAL return variance explained by (%):\n")
print(round(fevd_result$UAL * 100, 2))

plot(fevd_result,
     main = c("FEVD: DAL returns", "FEVD: UAL returns"))

# =============================================================================
#  10. SUMMARY
# =============================================================================
banner("10. SUMMARY")
cat("
  DAL (Delta) and UAL (United) are large US network carriers whose
  stock returns are tightly coupled through shared:
    • Fuel cost exposure  (jet fuel is ~20–25% of COGS for both)
    • Overlapping hub airports (e.g., Newark / JFK / Chicago)
    • Correlated demand cycles (business and leisure travel)
    • Common macro sensitivities (GDP, consumer confidence)

  If Granger causality is significant in at least one direction above,
  lagged returns of one carrier convey incremental information about
  future returns of the other — consistent with the VAR framework.

  Practical uses:
    – Pairs-trading signals (mean-reversion if cointegrated)
    – Stress testing: simulate a demand shock to one carrier
    – Portfolio construction: understand cross-carrier beta spillovers
")

banner("END OF ANALYSIS")