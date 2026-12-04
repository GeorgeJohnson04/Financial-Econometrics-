# =============================================================================
#  COINTEGRATION ANALYSIS: BITCOIN (BTC) AND ETHEREUM (ETH)
#  Frequency: Monthly (last observed price of each calendar month)
#  Prices sourced from Yahoo Finance via quantmod
#
#  Pipeline:
#    1.  Download and aggregate to monthly prices
#    2.  Plot raw price series (dual-axis) and log price series
#    3.  ADF unit root tests on log levels
#    4.  ADF unit root tests on log first-differences
#    5.  Engle–Granger two-step approach
#         Step 1 – OLS cointegrating regression
#         Step 2 – ADF test on OLS residuals
#    6.  Plot OLS residuals (potential cointegrating residual)
#    7.  Single-equation Error Correction Model (ECM) via dynlm
#    8.  Full ECM system via tsDyn
# =============================================================================

# ── 0. Packages ───────────────────────────────────────────────────────────────
library(urca)      # ur.df (ADF with full output)
library(tseries)   # adf.test (MacKinnon critical values)
library(dynlm)     # Dynamic linear models (single-equation ECM)
library(quantmod)  # getSymbols, to.monthly, Cl
library(tsDyn)     # Full two-equation ECM system
library(zoo)       # zoo objects for dynlm
library(vars)      # VARselect (lag selection for ECM)

# ── Helper: print a section banner ────────────────────────────────────────────
banner <- function(title) {
  line <- paste(rep("─", 72), collapse = "")
  cat("\n", line, "\n  ", title, "\n", line, "\n", sep = "")
}

# =============================================================================
#  1. DATA ACQUISITION AND MONTHLY AGGREGATION
# =============================================================================
banner("1. DOWNLOADING PRICE DATA — BTC-USD & ETH-USD (Yahoo Finance)")

# ETH began trading publicly in August 2015; align both series from that date
getSymbols("BTC-USD", from = "2015-08-01", auto.assign = TRUE)
getSymbols("ETH-USD", from = "2015-08-01", auto.assign = TRUE)

# Extract the single closing-price column before monthly aggregation.
# Cl() selects the close column and returns a one-column xts object,
# avoiding the multi-column ambiguity that causes the dimnames error.
BTC_close <- Cl(`BTC-USD`)
ETH_close <- Cl(`ETH-USD`)

# Collapse to monthly: last closing price of each calendar month
BTC_monthly <- to.monthly(BTC_close, indexAt = "lastof", OHLC = FALSE)
ETH_monthly <- to.monthly(ETH_close, indexAt = "lastof", OHLC = FALSE)

# Align on common months (inner join) and rename columns
prices <- merge(BTC_monthly, ETH_monthly, join = "inner")
colnames(prices) <- c("BTC", "ETH")
prices <- na.omit(prices)

cat("Common date range :", format(start(prices)), "to", format(end(prices)), "\n")
cat("Monthly observations:", nrow(prices), "\n")
cat("\nFirst six months of data:\n")
print(head(prices))
cat("\nLast six months of data:\n")
print(tail(prices))

# =============================================================================
#  2. LOG PRICE TRANSFORMATION
# =============================================================================
banner("2. LOG PRICE TRANSFORMATION")

# Cointegration analysis requires I(1) series; log prices are standard
# for assets spanning orders of magnitude
log_BTC <- log(prices[, "BTC"])
log_ETH <- log(prices[, "ETH"])

log_prices <- merge(log_BTC, log_ETH)
colnames(log_prices) <- c("log_BTC", "log_ETH")

cat("Summary statistics — log prices:\n\n")
print(summary(log_prices))

# =============================================================================
#  3. GRAPHICAL INSPECTION
# =============================================================================
banner("3. GRAPHICAL INSPECTION")

# ── 3a. Raw price series — dual vertical axis ─────────────────────────────────
# BTC trades at ~10–50x the price of ETH; a single axis would compress ETH
# into a flat line. Two independent y-axes allow both series to be readable.

btc_vec  <- as.numeric(prices[, "BTC"])
eth_vec  <- as.numeric(prices[, "ETH"])
date_vec <- index(prices)

par(mar = c(5, 5, 4, 5))   # extra right margin for second axis label

# Plot BTC on the left axis
plot(date_vec, btc_vec,
     type = "l",
     col  = "steelblue",
     lwd  = 2,
     axes = FALSE,
     xlab = "Date",
     ylab = "",
     main = "Bitcoin (BTC) and Ethereum (ETH): Monthly Closing Prices")

axis(1, at     = pretty(date_vec),
     labels = format(pretty(date_vec), "%Y-%m"))
axis(2, col        = "steelblue",
     col.axis   = "steelblue",
     las        = 1)
mtext("BTC Price (USD)", side = 2, line = 3.5, col = "steelblue", cex = 1)

# Overlay ETH on the right axis (new = TRUE reuses the plot frame)
par(new = TRUE)
plot(date_vec, eth_vec,
     type = "l",
     col  = "darkorange",
     lwd  = 2,
     axes = FALSE,
     xlab = "",
     ylab = "")

axis(4, col        = "darkorange",
     col.axis   = "darkorange",
     las        = 1)
mtext("ETH Price (USD)", side = 4, line = 3.5, col = "darkorange", cex = 1)

legend("topleft",
       legend = c("Bitcoin (BTC)", "Ethereum (ETH)"),
       col    = c("steelblue", "darkorange"),
       lwd    = 2,
       bty    = "n")

par(mar = c(5, 4, 4, 2))   # reset to default margins

# ── 3b. Log price series ──────────────────────────────────────────────────────
par(mfrow = c(2, 1), mar = c(4, 4, 3, 2))

plot(log_BTC,
     main        = "Bitcoin (BTC): Monthly Log Price",
     ylab        = "log(USD)",
     xlab        = "",
     col         = "steelblue",
     lwd         = 1.5,
     major.ticks = "years")

plot(log_ETH,
     main        = "Ethereum (ETH): Monthly Log Price",
     ylab        = "log(USD)",
     xlab        = "Date",
     col         = "darkorange",
     lwd         = 1.5,
     major.ticks = "years")

par(mfrow = c(1, 1))

# ── 3c. Log price series — overlaid, indexed to zero at origin ────────────────
btc_norm <- log_BTC - as.numeric(log_BTC[1])
eth_norm <- log_ETH - as.numeric(log_ETH[1])

par(mar = c(5, 5, 4, 2))
plot(btc_norm,
     main  = "BTC vs. ETH: Log Prices Indexed to Zero at Origin",
     ylab  = "Cumulative log-price change",
     xlab  = "Date",
     col   = "steelblue",
     lwd   = 1.8,
     ylim  = range(c(btc_norm, eth_norm), na.rm = TRUE))

lines(eth_norm, col = "darkorange", lwd = 1.8)
abline(h = 0, lty = 2, col = "grey70")

legend("topleft",
       legend = c("Bitcoin (BTC)", "Ethereum (ETH)"),
       col    = c("steelblue", "darkorange"),
       lwd    = 2,
       bty    = "n")

# ── 3d. Monthly log-returns ───────────────────────────────────────────────────
diff_BTC <- diff(log_BTC)[-1]
diff_ETH <- diff(log_ETH)[-1]

par(mfrow = c(2, 1), mar = c(4, 4, 3, 2))

plot(diff_BTC,
     main = "Bitcoin: Monthly Log-Returns",
     ylab = "Δ log(BTC)",
     col  = "steelblue",
     lwd  = 1.2)
abline(h = 0, lty = 2, col = "grey50")

plot(diff_ETH,
     main = "Ethereum: Monthly Log-Returns",
     ylab = "Δ log(ETH)",
     col  = "darkorange",
     lwd  = 1.2)
abline(h = 0, lty = 2, col = "grey50")

par(mfrow = c(1, 1))

# =============================================================================
#  4. ADF UNIT ROOT TESTS — LOG LEVELS
#  H0: the series contains a unit root (is non-stationary)
#  Use trend + constant for price levels (series may exhibit a drift)
# =============================================================================
banner("4. ADF UNIT ROOT TESTS — LOG LEVELS")

cat("─── Bitcoin log price ────────────────────────────────────────────────\n\n")
adf_btc_level <- ur.df(as.numeric(log_BTC), type = "trend", selectlags = "AIC")
print(summary(adf_btc_level))

cat("─── Ethereum log price ───────────────────────────────────────────────\n\n")
adf_eth_level <- ur.df(as.numeric(log_ETH), type = "trend", selectlags = "AIC")
print(summary(adf_eth_level))

# =============================================================================
#  5. ADF UNIT ROOT TESTS — LOG FIRST-DIFFERENCES
#  If log prices are I(1), their first differences should be I(0)
#  Use drift only (no trend) for return-like differenced series
# =============================================================================
banner("5. ADF UNIT ROOT TESTS — LOG FIRST-DIFFERENCES (MONTHLY RETURNS)")

cat("─── Δlog(BTC) ────────────────────────────────────────────────────────\n\n")
adf_btc_diff <- ur.df(as.numeric(diff_BTC), type = "drift", selectlags = "AIC")
print(summary(adf_btc_diff))

cat("─── Δlog(ETH) ────────────────────────────────────────────────────────\n\n")
adf_eth_diff <- ur.df(as.numeric(diff_ETH), type = "drift", selectlags = "AIC")
print(summary(adf_eth_diff))

# =============================================================================
#  6. ENGLE–GRANGER TWO-STEP APPROACH
#
#  Step 1: OLS regression of log(ETH) on log(BTC) to estimate the
#          long-run cointegrating vector β
#  Step 2: ADF test on the OLS residuals to determine whether the
#          residuals are stationary — the condition for cointegration
# =============================================================================
banner("6. ENGLE–GRANGER TWO-STEP APPROACH")

log_df <- data.frame(log_BTC = as.numeric(log_BTC),
                     log_ETH = as.numeric(log_ETH))

# ── Step 1: Cointegrating regression ──────────────────────────────────────────
cat("─── Step 1: OLS Regression  log(ETH) ~ log(BTC) ─────────────────────\n\n")

coint_reg    <- lm(log_ETH ~ log_BTC, data = log_df)
eg_residuals <- residuals(coint_reg)
print(summary(coint_reg))

# ── Step 2: ADF test on residuals ─────────────────────────────────────────────
# Specification: no constant, no trend — OLS residuals are mean-zero by
# construction and any trend is already absorbed by the regression
cat("─── Step 2: ADF Test on OLS Residuals ────────────────────────────────\n\n")

adf_test <- adf.test(eg_residuals, alternative = "stationary",k=0)
cat("\nADF Test on Residuals:\n")
print(adf_test)

# =============================================================================
#  7. RESIDUAL PLOT (POTENTIAL COINTEGRATING RESIDUAL)
#  A stationary residual oscillates around zero with no persistent drift;
#  ±1.96 SD bands are included as a visual stationarity reference
# =============================================================================
banner("7. OLS RESIDUAL PLOT — COINTEGRATING RESIDUAL")

resid_zoo <- zoo(eg_residuals, order.by = index(log_BTC))

par(mar = c(5, 5, 4, 2))
plot(resid_zoo,
     main = "Cointegrating Residual: log(ETH) − [α̂ + β̂·log(BTC)]",
     ylab = "Residual",
     xlab = "Date",
     col  = "darkred",
     lwd  = 1.4)
abline(h =  0,                         lty = 2, col = "grey50")
abline(h =  1.96 * sd(eg_residuals),  lty = 3, col = "grey70")
abline(h = -1.96 * sd(eg_residuals),  lty = 3, col = "grey70")
legend("topleft",
       legend = c("Residual", "Zero line", "±1.96 SD"),
       col    = c("darkred", "grey50", "grey70"),
       lty    = c(1, 2, 3),
       lwd    = c(1.4, 1, 1),
       bty    = "n")

# =============================================================================
#  8. SINGLE-EQUATION ERROR CORRECTION MODEL (ECM) — dynlm
#
#  Equation estimated:
#    Δlog(ETH)_t = γ · Δlog(BTC)_t + α · ê_{t−1} + ε_t
#
#  γ = short-run pass-through coefficient (BTC return → ETH return)
#  α = speed-of-adjustment; if cointegration holds, expect α < 0
#      (negative value means deviations from equilibrium are corrected)
#  ê_{t−1} = lagged OLS residual = the Error Correction Term (ECT)
# =============================================================================
banner("8. SINGLE-EQUATION ERROR CORRECTION MODEL (dynlm)")

log_btc_zoo  <- zoo(log_df$log_BTC, order.by = index(log_BTC))
log_eth_zoo  <- zoo(log_df$log_ETH, order.by = index(log_BTC))
resid_zoo_l1 <- lag(resid_zoo, k = -1)   # one-period lagged residual (ECT)

ecm_single <- dynlm(diff(log_eth_zoo) ~ diff(log_btc_zoo) + resid_zoo_l1)

cat("Dependent variable : Δlog(ETH)\n")
cat("Regressors         : Δlog(BTC) [short-run], ECT_{t−1} [error correction]\n\n")
print(summary(ecm_single))

# END OF ANALYSIS
