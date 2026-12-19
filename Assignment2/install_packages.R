# =============================================================================
# BDA400 - Assignment 2: Technical Analysis using R (Preliminary Stage)
# Author : Lipy Amin
# File   : install_packages.R
# Purpose: Install and load the R packages needed for technical analysis.
# =============================================================================

cat("R version:", R.version.string, "\n\n")

packages <- c("quantmod", "TTR", "xts", "zoo")

# Install from CRAN (RStudio mirror). Dependencies are installed automatically.
install.packages(packages, repos = "https://cran.rstudio.com/")

# Load each package and confirm the installed version
for (p in packages) {
  library(p, character.only = TRUE)
  cat(sprintf("%-10s version %s loaded\n", p, as.character(packageVersion(p))))
}
