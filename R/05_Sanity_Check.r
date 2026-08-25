# Sanity Checks for the China Rare Earth Price Index data and pipeline

source("R/01_Detect_Bubbles.R", encoding = "UTF-8")
source("R/02_Bubble_Detection_Pipeline.R", encoding = "UTF-8")
source("R/03_China_RareEarth.R", encoding = "UTF-8")  # wherever this file lives

# --- 1. Check the RAW file for parsing issues before any transformation ---
raw <- read.csv("Rare Earth Price Index.csv", stringsAsFactors = FALSE)
cat("Raw rows:", nrow(raw), "\n")
cat("Raw price column class:", class(raw$Rare.Earth.Price.Index), "\n")

raw$price_numeric <- suppressWarnings(as.numeric(raw$Rare.Earth.Price.Index))
bad_rows <- raw[is.na(raw$price_numeric) & !is.na(raw$Rare.Earth.Price.Index), ]
cat("Rows that failed to parse as numeric:", nrow(bad_rows), "\n")
print(bad_rows)

# Flag implausibly small values (catches truncation artifacts like "1")
suspicious <- raw[!is.na(raw$price_numeric) & raw$price_numeric < 50, ]
cat("\nRows with suspiciously low values (<50):\n")
print(suspicious)

# --- 2. Check the CLEANED weekly series the pipeline actually uses ---
price_df <- read_china_rare_earth_prices(
  file       = "Rare Earth Price Index.csv",
  date_col   = "date",
  price_col  = "Rare.Earth.Price.Index",
  start_date = "2016-07-03",
  frequency  = "weekly"
)

cat("\nCleaned weekly series rows:", nrow(price_df), "\n")
cat("Date range:", as.character(min(price_df$Date)), "to", as.character(max(price_df$Date)), "\n")

# Any NA log returns beyond the expected first-row NA?
na_returns <- which(is.na(price_df$log_return))
cat("\nRows with NA log_return (should just be row 1):", length(na_returns), "\n")
print(price_df[na_returns, ])

# Flag any single-week jump larger than +/-15% in log terms
# (15% is a generous threshold -- tune as needed once you see the distribution)
big_jumps <- which(abs(price_df$log_return) > log(1.15))
cat("\nWeeks with a >15% single-week price change:\n")
print(price_df[big_jumps, c("Date", "price", "log_return")])

# Quick look at the distribution of weekly log returns
cat("\nSummary of weekly log returns:\n")
print(summary(price_df$log_return))