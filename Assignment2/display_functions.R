# =============================================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary Stage)
# Author : Lipy Amin
# File   : display_functions.R
# Purpose: Customised functions to display the imported data and statistics
#          in several ways (tables, Yahoo-Finance-style quote, charts).
# =============================================================================

library(quantmod)

fmt_num <- function(x, d = 2) formatC(x, format = "f", digits = d, big.mark = ",")
fmt_pct <- function(x, d = 2) paste0(formatC(100 * x, format = "f", digits = d), "%")
fmt_vol <- function(x) {
  ifelse(x >= 1e9, paste0(fmt_num(x / 1e9), "B"),
  ifelse(x >= 1e6, paste0(fmt_num(x / 1e6), "M"),
  ifelse(x >= 1e3, paste0(fmt_num(x / 1e3), "K"), fmt_num(x, 0))))
}

# ---- 1. Raw data: first and last rows --------------------------------------
#' Print the first and last n rows of one stock's data frame.
display_stock_data <- function(df, symbol, n = 5) {
  cat("\n==============================================================\n")
  cat(" ", symbol, " | ", nrow(df), " trading days | ",
      format(min(df$Date)), " to ", format(max(df$Date)), "\n", sep = "")
  cat("==============================================================\n")
  cat("First", n, "rows:\n"); print(head(df, n), row.names = FALSE)
  cat("\nLast", n, "rows:\n");  print(tail(df, n), row.names = FALSE)
  cat("\nStructure:\n"); str(df)
  invisible(df)
}

#' Show every loaded stock with display_stock_data(). Also opens each data
#' frame in the RStudio data viewer when view = TRUE.
display_all_stocks <- function(stock_list, n = 5, view = FALSE) {
  for (sym in names(stock_list)) {
    display_stock_data(stock_list[[sym]], sym, n)
    if (view && interactive()) View(stock_list[[sym]], title = sym)
  }
}

# ---- 2. Yahoo-Finance-style quote summary -----------------------------------
#' Print a quote card similar to the "Summary" tab on finance.yahoo.com:
#' last close, change, day range, 52-week range, volume and average volume.
display_quote_summary <- function(df, symbol) {
  n    <- nrow(df)
  last <- df[n, ]
  prev <- df$Close[n - 1]
  chg  <- last$Close - prev
  yr   <- df[df$Date > max(df$Date) - 365, ]

  cat("\n----------------------------------------------\n")
  cat(sprintf(" %-10s  %s   %s%s (%s)\n", symbol, fmt_num(last$Close),
              ifelse(chg >= 0, "+", ""), fmt_num(chg),
              fmt_pct(chg / prev)))
  cat(sprintf(" As of close %s\n", format(last$Date, "%B %d, %Y")))
  cat("----------------------------------------------\n")
  cat(sprintf(" %-16s %s\n", "Previous Close", fmt_num(prev)))
  cat(sprintf(" %-16s %s\n", "Open",           fmt_num(last$Open)))
  cat(sprintf(" %-16s %s - %s\n", "Day's Range", fmt_num(last$Low), fmt_num(last$High)))
  cat(sprintf(" %-16s %s - %s\n", "52 Week Range", fmt_num(min(yr$Low)), fmt_num(max(yr$High))))
  cat(sprintf(" %-16s %s\n", "Volume",         fmt_vol(last$Volume)))
  cat(sprintf(" %-16s %s\n", "Avg. Volume",    fmt_vol(mean(tail(df$Volume, 63)))))
  cat("----------------------------------------------\n")
  invisible(NULL)
}

# ---- 3. Statistics table -----------------------------------------------------
#' Print the portfolio statistics table in a readable, rounded form.
display_statistics <- function(stats_table) {
  t <- stats_table
  money <- c("Mean", "Median", "Mode", "Std_Dev", "Min", "Max", "Last_Price",
             grep("^SMA", names(t), value = TRUE))
  for (col in money) t[[col]] <- round(t[[col]], 2)
  for (col in c("Mean_Daily_Ret", "SD_Daily_Ret", "Annual_Volatility", "Total_Return"))
    t[[col]] <- fmt_pct(t[[col]])
  t$Avg_Volume <- fmt_vol(t$Avg_Volume)

  cat("\n=== Price statistics (Adjusted close) ===\n")
  print(t[, c("Symbol", "Trading_Days", "Mean", "Median", "Mode", "Std_Dev",
              "Min", "Max", "Last_Price", grep("^SMA", names(t), value = TRUE))],
        row.names = FALSE)
  cat("\n=== Return & volume statistics ===\n")
  print(t[, c("Symbol", "Mean_Daily_Ret", "SD_Daily_Ret", "Annual_Volatility",
              "Total_Return", "Avg_Volume")], row.names = FALSE)
  invisible(t)
}

# ---- 4. Charts -----------------------------------------------------------------
#' Candlestick chart with volume and 20/50-day SMAs (quantmod chartSeries;
#' addVo() draws the volume panel).
plot_candlestick <- function(df, symbol, ma_short = 20, ma_long = 50) {
  x <- xts(df[, c("Open", "High", "Low", "Close", "Volume")], order.by = df$Date)
  chartSeries(x, name = paste(symbol, "- Daily Candlestick"), theme = chartTheme("white"),
              TA = sprintf("addVo();addSMA(n=%d,col='blue');addSMA(n=%d,col='red')",
                           ma_short, ma_long))
}

#' Line chart of the adjusted close with its moving averages.
plot_price_with_ma <- function(series, symbol) {
  plot(series$Date, series$Adjusted, type = "l", lwd = 1.5, col = "black",
       main = paste(symbol, "- Adjusted Close with Moving Averages"),
       xlab = "Date", ylab = "Price")
  lines(series$Date, series$SMA_short, col = "blue", lwd = 1.5)
  lines(series$Date, series$SMA_long,  col = "red",  lwd = 1.5)
  abline(h = mean(series$Adjusted, na.rm = TRUE), col = "grey50", lty = 2)
  legend("topleft", bty = "n",
         legend = c("Adjusted close", "SMA 20", "SMA 50", "Mean"),
         col = c("black", "blue", "red", "grey50"), lty = c(1, 1, 1, 2))
}

#' Histogram of daily returns with mean and median marked.
plot_return_histogram <- function(series, symbol) {
  r <- na.omit(series$Daily_Return) * 100
  hist(r, breaks = 40, col = "lightsteelblue", border = "white",
       main = paste(symbol, "- Distribution of Daily Returns"),
       xlab = "Daily return (%)")
  abline(v = mean(r), col = "red", lwd = 2)
  abline(v = median(r), col = "darkgreen", lwd = 2, lty = 2)
  legend("topright", bty = "n", legend = c("Mean", "Median"),
         col = c("red", "darkgreen"), lty = c(1, 2), lwd = 2)
}

#' Compare all stocks on one chart, each rebased to 100 on the first day.
plot_portfolio_comparison <- function(stock_list) {
  rebased <- lapply(stock_list, function(d) 100 * d$Adjusted / d$Adjusted[1])
  pal  <- c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd",
            "#8c564b", "#e377c2", "#17becf", "#7f7f7f", "#bcbd22")
  cols <- rep(pal, length.out = length(stock_list))
  yr <- range(unlist(rebased), na.rm = TRUE)
  plot(stock_list[[1]]$Date, rebased[[1]], type = "n", ylim = yr,
       main = "Portfolio Performance (rebased to 100)", xlab = "Date", ylab = "Index")
  for (i in seq_along(rebased))
    lines(stock_list[[i]]$Date, rebased[[i]], col = cols[i], lwd = 1.5)
  abline(h = 100, lty = 2, col = "grey50")
  legend("topleft", legend = names(stock_list), col = cols, lwd = 2, bty = "n", cex = 0.8)
}

#' Box plots of daily returns for every stock (spread = risk).
plot_return_boxplots <- function(stats) {
  r <- lapply(stats$by_stock, function(s) na.omit(s$series$Daily_Return) * 100)
  boxplot(r, col = "lightsteelblue", las = 2, outline = TRUE,
          main = "Daily Return Spread by Stock", ylab = "Daily return (%)")
  abline(h = 0, lty = 2, col = "grey50")
}

#' Bar chart comparing mean, median, mode and SD of each stock's price.
plot_statistics_bars <- function(stats_table) {
  m <- t(as.matrix(stats_table[, c("Mean", "Median", "Mode", "Std_Dev")]))
  colnames(m) <- stats_table$Symbol
  barplot(m, beside = TRUE, las = 2, col = c("steelblue", "orange", "darkgreen", "grey60"),
          main = "Mean, Median, Mode and Std. Dev. of Adjusted Close", ylab = "Price")
  legend("topleft", legend = rownames(m), bty = "n",
         fill = c("steelblue", "orange", "darkgreen", "grey60"))
}

#' Save every chart for every stock as PNG files in 'out_dir'.
save_all_charts <- function(stock_list, stats, out_dir = "output") {
  dir.create(out_dir, showWarnings = FALSE)
  for (sym in names(stock_list)) {
    f <- gsub("\\.", "_", sym)
    png(file.path(out_dir, paste0(f, "_candlestick.png")), 1000, 650)
    plot_candlestick(stock_list[[sym]], sym); dev.off()
    png(file.path(out_dir, paste0(f, "_price_ma.png")), 1000, 600)
    plot_price_with_ma(stats$by_stock[[sym]]$series, sym); dev.off()
    png(file.path(out_dir, paste0(f, "_returns_hist.png")), 900, 600)
    plot_return_histogram(stats$by_stock[[sym]]$series, sym); dev.off()
  }
  png(file.path(out_dir, "portfolio_comparison.png"), 1100, 650)
  plot_portfolio_comparison(stock_list); dev.off()
  png(file.path(out_dir, "portfolio_return_boxplots.png"), 1000, 650)
  plot_return_boxplots(stats); dev.off()
  png(file.path(out_dir, "portfolio_statistics_bars.png"), 1100, 650)
  plot_statistics_bars(stats$table); dev.off()
  message("Charts saved to ", normalizePath(out_dir))
}
