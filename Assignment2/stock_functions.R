# =============================================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary Stage)
# Author : Lipy Amin
# File   : stock_functions.R
# Purpose: Utility functions to (1) read the portfolio file, (2) import stock
#          data with quantmod, and (3) compute basic statistics for each stock.
# =============================================================================

# ---- 0. Package setup --------------------------------------------------------
# Installs any missing package the first time, then loads all of them.
required_packages <- c("quantmod", "TTR", "xts", "zoo")

install_if_missing <- function(pkgs) {
  missing <- pkgs[!pkgs %in% rownames(installed.packages())]
  if (length(missing) > 0) {
    message("Installing missing packages: ", paste(missing, collapse = ", "))
    install.packages(missing, repos = "https://cran.rstudio.com/")
  }
  invisible(lapply(pkgs, library, character.only = TRUE))
}

install_if_missing(required_packages)


# ---- 1. Read the portfolio file ---------------------------------------------
#' Read stock symbols from a text file (one symbol per line).
#' Blank lines and lines starting with '#' are ignored; symbols are upper-cased
#' and duplicates are removed.
read_portfolio <- function(file = "portfolio.txt") {
  if (!file.exists(file)) {
    stop("Portfolio file not found: ", normalizePath(file, mustWork = FALSE))
  }
  symbols <- trimws(readLines(file, warn = FALSE))
  symbols <- symbols[symbols != "" & !startsWith(symbols, "#")]
  unique(toupper(symbols))
}


# ---- 2. Import and load stock data ------------------------------------------
#' Read 'portfolio.txt' and download daily OHLCV data for every symbol from
#' Yahoo Finance using quantmod::getSymbols().
#'
#' @param file  path to the portfolio file
#' @param from  start date (default: 1 year ago)
#' @param to    end date (default: today)
#' @return a named list of data frames, one per stock symbol. Each data frame
#'         has the columns Date, Open, High, Low, Close, Volume, Adjusted.
#'         Each data frame is ALSO assigned to the global environment under a
#'         clean name (e.g. RY.TO -> RY_TO) so it can be used directly.
load_stock_data <- function(file = "portfolio.txt",
                            from = Sys.Date() - 365,
                            to   = Sys.Date()) {
  symbols    <- read_portfolio(file)
  stock_list <- list()

  for (sym in symbols) {
    message("Downloading ", sym, " ...")
    xts_data <- tryCatch(
      getSymbols(sym, src = "yahoo", from = from, to = to,
                 auto.assign = FALSE, warnings = FALSE),
      error = function(e) {
        warning("Could not download ", sym, ": ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(xts_data)) next

    df <- xts_to_df(xts_data)
    stock_list[[sym]] <- df

    # store each stock as its own data frame as well
    assign(make.names(gsub("\\.", "_", sym)), df, envir = .GlobalEnv)
  }

  message("Loaded ", length(stock_list), " of ", length(symbols), " symbols.")
  stock_list
}

#' Convert a quantmod xts object to a tidy data frame with standard names.
xts_to_df <- function(x) {
  df <- data.frame(Date = index(x), coredata(x), row.names = NULL)
  # quantmod names columns like "AAPL.Open"; keep only the field name
  names(df)[-1] <- sub("^.*\\.", "", names(df)[-1])
  df
}


# ---- 3. Basic statistics -----------------------------------------------------
#' Statistical mode. Prices are continuous, so values are rounded to
#' 'digits' decimal places before counting how often each value occurs.
#' If several values tie, the first (lowest) is returned.
stat_mode <- function(x, digits = 0) {
  x <- round(na.omit(x), digits)
  if (length(x) == 0) return(NA)
  counts <- table(x)
  as.numeric(names(counts)[which.max(counts)])
}

#' Compute basic statistics for one stock's data frame.
#'
#' @param df        data frame from load_stock_data()
#' @param price_col price column to analyse (default "Adjusted")
#' @param ma_short  short moving-average window in trading days (default 20)
#' @param ma_long   long  moving-average window in trading days (default 50)
#' @return a list with:
#'   $summary - one-row data frame (mean, median, mode, sd, min, max,
#'              latest SMA values, average volume, return statistics)
#'   $series  - the original data frame plus SMA_short, SMA_long, EMA_short
#'              and Daily_Return columns
calculate_statistics <- function(df, price_col = "Adjusted",
                                 ma_short = 20, ma_long = 50) {
  price <- df[[price_col]]
  if (is.null(price)) stop("Column '", price_col, "' not found.")

  series <- df
  series$SMA_short    <- if (length(price) >= ma_short) SMA(price, n = ma_short) else NA
  series$SMA_long     <- if (length(price) >= ma_long)  SMA(price, n = ma_long)  else NA
  series$EMA_short    <- if (length(price) >= ma_short) EMA(price, n = ma_short) else NA
  series$Daily_Return <- c(NA, diff(price) / head(price, -1))

  ret  <- na.omit(series$Daily_Return)
  last <- nrow(series)

  summary <- data.frame(
    Start_Date       = min(df$Date),
    End_Date         = max(df$Date),
    Trading_Days     = nrow(df),
    Mean             = mean(price, na.rm = TRUE),
    Median           = median(price, na.rm = TRUE),
    Mode             = stat_mode(price),
    Std_Dev          = sd(price, na.rm = TRUE),
    Min              = min(price, na.rm = TRUE),
    Max              = max(price, na.rm = TRUE),
    Last_Price       = price[last],
    SMA_short_Latest = series$SMA_short[last],
    SMA_long_Latest  = series$SMA_long[last],
    Avg_Volume       = mean(df$Volume, na.rm = TRUE),
    Mean_Daily_Ret   = mean(ret),
    SD_Daily_Ret     = sd(ret),
    Annual_Volatility = sd(ret) * sqrt(252),
    Total_Return     = price[last] / price[1] - 1
  )
  names(summary)[names(summary) == "SMA_short_Latest"] <- paste0("SMA", ma_short, "_Latest")
  names(summary)[names(summary) == "SMA_long_Latest"]  <- paste0("SMA", ma_long,  "_Latest")

  list(summary = summary, series = series)
}

#' Apply calculate_statistics() to every stock in the list.
#' @return a list with $by_stock (per-stock results) and $table (one data
#'         frame with one row of summary statistics per symbol).
calculate_portfolio_statistics <- function(stock_list, ...) {
  by_stock <- lapply(stock_list, calculate_statistics, ...)
  table <- do.call(rbind, lapply(names(by_stock), function(s)
    cbind(Symbol = s, by_stock[[s]]$summary)))
  rownames(table) <- NULL
  table
  list(by_stock = by_stock, table = table)
}
