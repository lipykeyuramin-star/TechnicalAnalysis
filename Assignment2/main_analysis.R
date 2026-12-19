# =============================================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary Stage)
# Author : Lipy Amin
# File   : main_analysis.R
# Purpose: Run the whole preliminary analysis end to end.
# How to run: open the TechnicalAnalysis project in RStudio, set the working
#   directory to the Assignment2 folder (Session > Set Working Directory >
#   To Source File Location) and click "Source".
# =============================================================================

# Work from the folder this script is saved in, so the relative paths below work
script_dir <- tryCatch(dirname(sys.frame(1)$ofile), error = function(e) NULL)
if (!is.null(script_dir)) setwd(script_dir)
cat("Working directory:", getwd(), "\n")

source("stock_functions.R")
source("display_functions.R")

# 1. Import one year of daily data for every symbol in portfolio.txt
stocks <- load_stock_data("portfolio.txt",
                          from = Sys.Date() - 365, to = Sys.Date())
if (length(stocks) == 0) stop("No stock data was downloaded - check the internet connection.")

# 2. Display the imported data frames
display_all_stocks(stocks, n = 5, view = FALSE)   # set view = TRUE to open RStudio viewer
for (sym in names(stocks)) display_quote_summary(stocks[[sym]], sym)

# 3. Compute statistics (moving averages, mean, mode, median, std. dev.)
stats <- calculate_portfolio_statistics(stocks, price_col = "Adjusted",
                                        ma_short = 20, ma_long = 50)
display_statistics(stats$table)

# 4. Visualise (shown in the RStudio Plots pane)
plot_candlestick(stocks[[1]], names(stocks)[1])
plot_price_with_ma(stats$by_stock[[1]]$series, names(stocks)[1])
plot_return_histogram(stats$by_stock[[1]]$series, names(stocks)[1])
plot_portfolio_comparison(stocks)
plot_return_boxplots(stats)
plot_statistics_bars(stats$table)

# 5. Save every chart and the statistics table to the output folder
save_all_charts(stocks, stats, out_dir = "output")
write.csv(stats$table, file.path("output", "portfolio_statistics.csv"), row.names = FALSE)
