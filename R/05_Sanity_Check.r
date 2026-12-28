# ============================================================
# Sanity checks for the China Rare Earth Price Index
# ============================================================

source("R/00_Date_Config.r", encoding = "UTF-8")
source("R/02_Bubble_Detection_Pipeline.r", encoding = "UTF-8")
source("R/03_China_RareEarth.r", encoding = "UTF-8")

input_file <- "Rare Earth Price Index.csv"
date_col <- "date"
price_col <- "Rare.Earth.Price.Index"

# 1. Check raw input parsing before transformations.
raw <- read.csv(input_file, stringsAsFactors = FALSE)
if (!all(c(date_col, price_col) %in% names(raw))) {
  stop("Expected input columns not found. Available columns: ",
       paste(names(raw), collapse = ", "))
}

cat("Raw rows:", nrow(raw), "\n")
cat("Raw price column class:", paste(class(raw[[price_col]]), collapse = ", "), "\n")

raw$price_numeric <- suppressWarnings(as.numeric(raw[[price_col]]))
bad_rows <- raw[is.na(raw$price_numeric) & !is.na(raw[[price_col]]), , drop = FALSE]
cat("Rows that failed to parse as numeric:", nrow(bad_rows), "\n")
print(bad_rows)

# Flag unusually small values for inspection; this is diagnostic, not a
# claim that every value below 50 is invalid.
suspicious <- raw[!is.na(raw$price_numeric) & raw$price_numeric < 50, , drop = FALSE]
cat("\nRows with suspiciously low values (<50):\n")
print(suspicious)

# 2. Check the same bounded weekly series used by the analysis pipeline.
price_df <- read_china_rare_earth_prices(
  file = input_file,
  date_col = date_col,
  price_col = price_col,
  start_date = SAMPLE_START,
  end_date = SAMPLE_END,
  frequency = "weekly"
)

if (!nrow(price_df)) stop("No China observations remain in the configured sample window.")

cat("\nCleaned weekly series rows:", nrow(price_df), "\n")
cat("Date range:", as.character(min(price_df$Date)), "to",
    as.character(max(price_df$Date)), "\n")

# There should normally be one NA return: the first observation.
na_returns <- which(is.na(price_df$log_return))
cat("\nRows with NA log_return (expected first row only):", length(na_returns), "\n")
print(price_df[na_returns, , drop = FALSE])

# Flag weekly changes above a generous 15% log-return threshold.
big_jumps <- which(is.finite(price_df$log_return) & abs(price_df$log_return) > log(1.15))
cat("\nWeeks with a >15% single-week price change:\n")
print(price_df[big_jumps, c("Date", "price", "log_return"), drop = FALSE])

cat("\nSummary of weekly log returns:\n")
print(summary(price_df$log_return))
