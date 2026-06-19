# ============================================================
# 1. PACKAGES
# ============================================================

library(quantmod)
library(exuber)
library(ggplot2)
library(dplyr)

# ============================================================
# 2. DOWNLOAD DATA (15 YEARS)
# ============================================================

getSymbols("MP", src = "yahoo", from = Sys.Date() - 365 * 15)

mp <- data.frame(
  Date = as.Date(index(MP)),
  Close = as.numeric(Cl(MP))
)

mp <- na.omit(mp)

write.csv(mp, "MP.csv", row.names = FALSE)

# ============================================================
# 3. EDA
# ============================================================

mp$log_price <- log(mp$Close)
mp$log_return <- c(NA, diff(mp$log_price))

cat("Mean return:", mean(mp$log_return, na.rm = TRUE), "\n")
cat("Volatility :", sd(mp$log_return, na.rm = TRUE), "\n")

ggplot(mp, aes(Date, Close)) +
  geom_line() +
  labs(
    title = "MP Materials - Close Price",
    y = "Price (USD)"
  )

ggplot(mp, aes(Date, log_return)) +
  geom_line() +
  labs(
    title = "MP Materials - Daily Log Returns",
    y = "Log Return"
  )

# ============================================================
# 4. SADF / GSADF TEST
# ============================================================

y <- na.omit(mp$log_price)

radf_obj <- radf(y)

summary(radf_obj)

sadf_stat  <- radf_obj$sadf
gsadf_stat <- radf_obj$gsadf

cat("SADF :", sadf_stat, "\n")
cat("GSADF:", gsadf_stat, "\n")

# ============================================================
# 5. MONTE CARLO CRITICAL VALUES
# ============================================================

set.seed(42)

cv <- radf_mc_cv(
  n = length(y),
  nrep = 2000
)

# ============================================================
# 6. TEST RESULTS
# ============================================================

summary(radf_obj, cv = cv)

sadf_cv  <- cv$sadf
gsadf_cv <- cv$gsadf

cat("\n============================\n")
cat("SADF RESULTS\n")
cat("============================\n")

cat("Statistic :", round(sadf_stat, 4), "\n")
cat("95% CV    :", round(sadf_cv["95%"], 4), "\n")

if (sadf_stat > sadf_cv["95%"]) {
  cat("Result    : Reject H0 (bubble evidence at 5%)\n")
} else {
  cat("Result    : Cannot reject H0 at 5%\n")
}

cat("\n============================\n")
cat("GSADF RESULTS\n")
cat("============================\n")

cat("Statistic :", round(gsadf_stat, 4), "\n")
cat("95% CV    :", round(gsadf_cv["95%"], 4), "\n")

if (gsadf_stat > gsadf_cv["95%"]) {
  cat("Result    : Reject H0 (bubble evidence at 5%)\n")
} else {
  cat("Result    : Cannot reject H0 at 5%\n")
}

# ============================================================
# 7. BSADF SEQUENCE
# ============================================================

bsadf_series <- as.numeric(unlist(radf_obj$bsadf))

bsadf_series <- bsadf_series[is.finite(bsadf_series)]

results <- data.frame(
  Date = tail(mp$Date, length(bsadf_series)),
  BSADF = bsadf_series
)

cat("\nBSADF observations:", length(bsadf_series), "\n")

cat("\n============================\n")
cat("BSADF SUMMARY\n")
cat("============================\n")

summary(bsadf_series)

cat("\nMaximum BSADF:", max(bsadf_series, na.rm = TRUE), "\n")

# ============================================================
# 8. BSADF PLOT
# ============================================================

bsadf_plot <- ggplot(
  results,
  aes(x = Date, y = BSADF)
) +
  geom_line(color = "darkorange", linewidth = 0.7) +
  labs(
    title = "BSADF Sequence (MP Materials)",
    subtitle = "Dashed line = 95% critical value",
    x = "Date",
    y = "BSADF Statistic"
  ) +
  theme_minimal()

print(bsadf_plot)


cat("\nDATE DIAGNOSTICS\n")

print(class(mp$Date))
print(class(results$Date))

print(head(results$Date))

print(results$Date[116])
print(results$Date[129])
print(results$Date[133])

# ============================================================
# 9. DATE-STAMPING OF BUBBLES
# ============================================================

bubble_periods <- datestamp(
  radf_obj,
  cv = cv,
  min_duration = 5
)

print(bubble_periods)

bubble_df <- as.data.frame(bubble_periods)

if (nrow(bubble_df) > 0) {

  bubble_df$StartDate <- results$Date[
    pmin(bubble_df$series1.Start, nrow(results))
  ]

  bubble_df$PeakDate <- results$Date[
    pmin(bubble_df$series1.Peak, nrow(results))
  ]

  bubble_df$EndDate <- results$Date[
    pmin(bubble_df$series1.End, nrow(results))
  ]

  cat("\n============================\n")
  cat("BUBBLE PERIODS (DATES)\n")
  cat("============================\n")

  print(
    bubble_df[, c(
      "StartDate",
      "PeakDate",
      "EndDate",
      "series1.Duration"
    )]
  )
}

# ============================================================
# 10. OFFICIAL EXUBER VISUALIZATION
# ============================================================

autoplot(radf_obj, cv = cv)