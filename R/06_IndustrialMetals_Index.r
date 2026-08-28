# ============================================================
# EDA: INDUSTRIAL METALS INDEX
# ============================================================

library(quantmod)
library(dplyr)

ticker <- "PMETAINDEXM"

suppressWarnings(getSymbols(ticker, src = "FRED"))

raw <- get(ticker)

metals <- data.frame(
  Date = as.Date(index(raw)),
  value = as.numeric(raw)
) %>%
  na.omit() %>%
  filter(Date >= as.Date("2016-01-01")) %>%
  mutate(
    Month = as.Date(cut(Date, "month"))
  ) %>%
  group_by(Month) %>%
  slice_tail(n = 1) %>%
  ungroup() %>%
  arrange(Month) %>%
  mutate(
  return = c(NA, diff(log(value)))
 ) %>%
  na.omit()

cat("\n--- EDA: Industrial Metals Index ---\n")
cat("Data frequency: monthly\n")
cat("Observations:", nrow(metals), "\n")
cat("Start date  :", as.character(min(metals$Month)), "\n")
cat("End date    :", as.character(max(metals$Month)), "\n")
cat("Mean return :", mean(metals$return), "\n")
cat("Volatility  :", sd(metals$return), "\n")

write.csv(
  metals,
  "dataset/processed/industrial_metals_monthly.csv",
  row.names = FALSE
)