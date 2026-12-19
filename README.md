# TechnicalAnalysis

BDA400 – Data Science Tools and Techniques  
Student: **Lipy Amin**

A three-stage technical analysis project in R. Each assignment lives in its own folder.

| Folder | Stage | Contents |
|---|---|---|
| `Assignment2/` | Preliminary stage – setup, data import, basic statistics | `portfolio.txt`, `stock_functions.R`, `display_functions.R`, `main_analysis.R`, report |

## Running Assignment 2

1. Open RStudio and set the working directory to `Assignment2/`.
2. Run `install.packages(c("quantmod", "TTR"))` once (the script also installs missing packages).
3. `source("main_analysis.R")`

The script reads the symbols in `portfolio.txt`, downloads one year of daily prices from
Yahoo Finance with **quantmod**, computes moving averages, mean, median, mode and standard
deviation for each stock, prints the data and statistics, and saves charts to `Assignment2/output/`.
