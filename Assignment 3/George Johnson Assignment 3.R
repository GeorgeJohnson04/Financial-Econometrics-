## =============================================================================
##  ASSIGNMENT 3 - FINANCIAL ECONOMETRICS
##  VAR (Delta vs United)  and  Cointegration (Bitcoin vs Ethereum)
##  George Johnson
##
##  What this file does:
##    1. Runs the two course scripts exactly as provided
##    2. Saves everything they print to a text file
##    3. Saves every chart they draw as a PNG
##    4. Builds the images that go in the report template boxes
##
##  How to run:
##    - Keep this file in the same folder as the two course scripts
##      ("VAR Airlines Delta vs United.R" and "COINT Bitcoin vs Ethereum.R")
##    - RStudio: Session > Set Working Directory > To Source File Location
##    - Run the whole file (Ctrl+Shift+Enter, or the Source button)
##    - Everything is written to the "Assignment 3 Outputs" folder
##
##  Packages (install once if needed):
##    install.packages(c("vars", "urca", "tseries", "dynlm", "tsDyn",
##                       "quantmod", "zoo"))
##
##  Note: the data download runs up to today's date, so numbers move a
##  little each time the code is run.
## =============================================================================

out_dir <- "Assignment 3 Outputs"
dir.create(out_dir, showWarnings = FALSE)

RES <- 300                                        # image resolution (pixels per inch)
windowsFonts(Consolas = windowsFont("Consolas"))  # console-style font for text images


## -----------------------------------------------------------------------------
##  1. RUN A COURSE SCRIPT AND KEEP ITS OUTPUT
## -----------------------------------------------------------------------------
## Every chart the script draws becomes its own PNG ("VAR chart 01.png", ...)
## and everything it prints is saved to "<name> console output.txt".
## print.eval = TRUE makes source() behave like running the file line by line,
## so the xts price charts in the cointegration script are drawn too.

run_course_script <- function(script, name) {
  log_file <- file.path(out_dir, paste(name, "console output.txt"))

  png(file.path(out_dir, paste(name, "chart %02d.png")),
      width = 10, height = 6.5, units = "in", res = 150)
  sink(log_file)
  on.exit({ sink(); dev.off() })

  source(script, echo = FALSE, print.eval = TRUE, encoding = "UTF-8")

  invisible(log_file)
}

# The IRF confidence bands come from a random bootstrap, so fix the seed
# to make them repeatable.
set.seed(123)
var_log   <- run_course_script("VAR Airlines Delta vs United.R", "VAR")
coint_log <- run_course_script("COINT Bitcoin vs Ethereum.R",   "COINT")


## -----------------------------------------------------------------------------
##  2. HELPERS FOR THE REPORT IMAGES
## -----------------------------------------------------------------------------

## Read a console log back in
read_log <- function(file) readLines(file, encoding = "UTF-8", warn = FALSE)

## Take the block of lines from the first line starting with `from`
## through the first later line starting with `to`
grab <- function(txt, from, to) {
  t <- trimws(txt)
  i <- which(startsWith(t, from))[1]
  j <- i - 1 + which(startsWith(t[i:length(t)], to))[1]
  if (is.na(i) || is.na(j)) stop("Could not find: ", from, " ... ", to)
  txt[i:j]
}

## Clean a block for display: tabs to spaces, no trailing spaces,
## no runs of blank lines, shorter "──── title ────" header bars
tidy <- function(x) {
  x <- vapply(x, function(s) {                     # expand tabs (8-column stops)
    while (grepl("\t", s)) {
      pos <- regexpr("\t", s)
      s <- sub("\t", strrep(" ", 8 - (pos - 1) %% 8), s)
    }
    s
  }, "", USE.NAMES = FALSE)
  x <- sub("\\s+$", "", x)
  x <- sub("(─── .*?) ─+$", "\\1 ───", x)          # trim long header bars
  x <- x[!grepl("^─+$", x)]                        # drop full-width rule lines
  keep <- !(x == "" & c(FALSE, head(x, -1) == "")) # collapse blank runs
  x <- x[keep]
  while (length(x) && x[1] == "") x <- x[-1]
  while (length(x) && x[length(x)] == "") x <- x[-length(x)]
  x
}

## Section titles (e.g. "7. GRANGER ..." or "─── Step 1 ...") are drawn in bold blue
is_title <- function(x) grepl("^\\s*(\\d+\\. |─── )", x)

## Draw console text into a PNG of an exact size.
##   cols: list of text blocks shown side by side
##   band: optional block shown full width underneath the columns
## The font size is the largest that fits everything in the image.
console_png <- function(file, w, h, cols, band = NULL) {
  png(file, width = w, height = h, units = "in", res = RES, bg = "white")
  on.exit(dev.off())
  par(mar = c(0, 0, 0, 0), family = "Consolas")
  plot.new()
  plot.window(c(0, w), c(0, h), xaxs = "i", yaxs = "i")   # 1 unit = 1 inch

  pad <- 0.10; gap <- 0.30
  col_w <- (w - 2 * pad - gap * (length(cols) - 1)) / length(cols)
  n_top <- max(lengths(cols))
  n_all <- n_top + if (is.null(band)) 0 else length(band) + 1

  # largest text size that fits the widest line and the total line count
  widest  <- function(x) max(strwidth(x, units = "inches", font = 2))
  cex_w   <- col_w / max(sapply(cols, widest))
  if (!is.null(band)) cex_w <- min(cex_w, (w - 2 * pad) / widest(band))
  line_in <- par("ps") / 72                               # 1 line at cex = 1
  cex     <- min(cex_w, (h - 2 * pad) / (n_all * line_in * 1.25), 1)
  step    <- min((h - 2 * pad) / n_all, cex * line_in * 1.6)
  y0      <- h - (h - step * n_all) / 2                   # centre the block

  draw <- function(x, left, top) {
    for (k in seq_along(x)) {
      ttl <- is_title(x[k])
      text(left, top - (k - 1) * step, if (ttl) trimws(x[k]) else x[k],
           adj = c(0, 1), cex = cex, font = if (ttl) 2 else 1,
           col = if (ttl) "#1f3b73" else "black")
    }
  }

  for (k in seq_along(cols)) {
    left <- pad + (k - 1) * (col_w + gap)
    draw(cols[[k]], left, y0)
    if (k > 1)                                            # divider between columns
      segments(left - gap / 2, y0, left - gap / 2, y0 - n_top * step,
               col = "grey80", lwd = 1)
  }
  if (!is.null(band)) {
    y_band <- y0 - (n_top + 1) * step
    segments(pad, y_band + step / 2, w - pad, y_band + step / 2, col = "grey80")
    draw(band, pad, y_band)
  }
}

## Open a PNG for a chart. `scale` > 1 makes text and lines smaller,
## so the course chart (titles included) fits a small report box.
chart_png <- function(file, w, h, scale = 1) {
  png(file, width = round(w * RES), height = round(h * RES),
      res = RES / scale, bg = "white")
}

## Image sizes in inches = the inside of each report template box
size <- list(
  var_results = c(6.810, 3.731),   # VAR, initial tests
  irf         = c(3.365, 3.657),   # VAR, other outputs (two charts side by side)
  eg_adf      = c(6.810, 3.731),   # Cointegration, initial tests
  ecm_text    = c(3.567, 4.119),   # Cointegration, other outputs (left)
  ecm_resid   = c(3.163, 4.119)    # Cointegration, other outputs (right)
)
img <- function(name) file.path(out_dir, paste0("A3 report - ", name, ".png"))

var_txt   <- read_log(var_log)
coint_txt <- read_log(coint_log)


## -----------------------------------------------------------------------------
##  3. VAR, INITIAL TESTS  -  two-equation VAR results + Granger causality
## -----------------------------------------------------------------------------
# left column : model header + equation for DAL
# right column: equation for UAL + residual covariance / correlation matrices
# underneath  : Granger causality results (section 7 of the script)
var_left  <- tidy(grab(var_txt, "VAR Estimation Results:", "F-statistic"))
var_right <- tidy(head(grab(var_txt, "Estimation results for equation UAL:",
                            "7. GRANGER"), -1))
granger   <- tidy(head(grab(var_txt, "7. GRANGER", "8. IMPULSE"), -1))

console_png(img("VAR results"), size$var_results[1], size$var_results[2],
            cols = list(var_left, var_right), band = granger)


## -----------------------------------------------------------------------------
##  4. VAR, OTHER OUTPUTS  -  impulse response charts (course plotting code)
## -----------------------------------------------------------------------------
## Same plot calls as the course script. The only addition is smaller outer
## margins (mar.multi / oma.multi): the vars defaults are sized for a full
## page and would squeeze the chart to about an inch wide in a half box.
irf_margins <- list(mar.multi = c(0, 4, 0, 1), oma.multi = c(5, 1, 4, 1))

chart_png(img("IRF UAL to DAL"), size$irf[1], size$irf[2], scale = 1.35)
plot(irf_UAL_DAL,
     main = "IRF: UAL shock → DAL response",
     ylab = "DAL log-return",
     xlab = "Trading days ahead",
     mar.multi = irf_margins$mar.multi, oma.multi = irf_margins$oma.multi)
dev.off()

chart_png(img("IRF DAL to UAL"), size$irf[1], size$irf[2], scale = 1.35)
plot(irf_DAL_UAL,
     main = "IRF: DAL shock → UAL response",
     ylab = "UAL log-return",
     xlab = "Trading days ahead",
     mar.multi = irf_margins$mar.multi, oma.multi = irf_margins$oma.multi)
dev.off()


## -----------------------------------------------------------------------------
##  5. COINTEGRATION, INITIAL TESTS  -  Engle-Granger regression, ADF on the
##     residuals, and the ADF unit-root tests on log levels and differences
## -----------------------------------------------------------------------------
# left column : Engle-Granger step 1 (OLS regression) and step 2 (ADF on residuals)
step1   <- tidy(grab(coint_txt, "─── Step 1", "F-statistic"))
step2   <- tidy(grab(coint_txt, "─── Step 2", "alternative hypothesis"))
eg_left <- c(step1, "", step2)

# right column: ADF unit-root tests on log levels and log differences.
# From each summary(ur.df(...)) keep the script's header line, the test
# statistic and the critical values table.
title_line <- function(txt, from) trimws(txt[startsWith(trimws(txt), from)][1])

adf_block <- function(header, next_header) {
  b <- head(grab(coint_txt, header, next_header), -1)   # stop before next header
  b <- b[grep("^Value of test-statistic", b)[1]:length(b)]
  c(tidy(grab(coint_txt, header, header)), b[nzchar(trimws(b))])
}

eg_right <- tidy(c(
  title_line(coint_txt, "4. ADF UNIT ROOT"),
  adf_block("─── Bitcoin log price",  "─── Ethereum log price"), "",
  adf_block("─── Ethereum log price", "5. ADF UNIT ROOT"),       "",
  title_line(coint_txt, "5. ADF UNIT ROOT"),
  adf_block("─── Δlog(BTC)",          "─── Δlog(ETH)"),          "",
  adf_block("─── Δlog(ETH)",          "6. ENGLE")
))

console_png(img("Engle-Granger and ADF"), size$eg_adf[1], size$eg_adf[2],
            cols = list(eg_left, eg_right))


## -----------------------------------------------------------------------------
##  6. COINTEGRATION, OTHER OUTPUTS  -  ECM results + cointegrating residual
## -----------------------------------------------------------------------------
ecm <- tidy(c(grab(coint_txt, "8. SINGLE-EQUATION", "8. SINGLE-EQUATION"),
              grab(coint_txt, "Dependent variable", "F-statistic")))

console_png(img("ECM output"), size$ecm_text[1], size$ecm_text[2],
            cols = list(ecm))

# Course plotting code for the cointegrating residual (section 7 of the script)
chart_png(img("Cointegrating residual"), size$ecm_resid[1], size$ecm_resid[2],
          scale = 1.9)   # small enough for the full title to fit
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
dev.off()

cat("\nDone. Outputs saved in:", normalizePath(out_dir), "\n")
