# ============================================================
# 1. PACKAGES
# ============================================================

library(quantmod)
library(exuber)
library(ggplot2)
library(dplyr)

# ============================================================
# 2. DOWNLOAD DATA
# ============================================================

getSymbols("MP", src = "yahoo", from = Sys.Date() - 365 * 5)

mp <- data.frame(
  Date = index(MP),
  Close = as.numeric(Cl(MP))
)

write.csv(mp, "MP.csv", row.names = FALSE)

# ============================================================
# 3. EDA
# ============================================================

mp$log_price <- log(mp$Close)
mp$log_return <- c(NA, diff(mp$log_price))

cat("Mean return:", mean(mp$log_return, na.rm = TRUE), "\n")
cat("Volatility :", sd(mp$log_return, na.rm = TRUE), "\n")

# Price plot
ggplot(mp, aes(Date, Close)) +
  geom_line() +
  labs(title = "MP Materials - Close Price",
       y = "Price (USD)")

# Return plot
ggplot(mp, aes(Date, log_return)) +
  geom_line() +
  labs(title = "MP Materials - Daily Log Returns",
       y = "Log Return")

# ============================================================
# 4. SADF / GSADF TEST
# ============================================================

y <- na.omit(mp$log_price)

# exuber automatically chooses the recursive windows
radf_obj <- radf(y)

# Test statistics
summary(radf_obj)

# Extract statistics
sadf_stat  <- radf_obj$sadf
gsadf_stat <- radf_obj$gsadf

cat("SADF :", sadf_stat, "\n")
cat("GSADF:", gsadf_stat, "\n")

# ============================================================
# # ============================================================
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

# Extract statistics
sadf_stat  <- radf_obj$sadf
gsadf_stat <- radf_obj$gsadf

# Extract critical values
sadf_cv <- cv$sadf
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
## ============================================================
# 7. BSADF SEQUENCE (DATE-STAMPING)
# ============================================================

# Extract BSADF safely
bsadf_series <- radf_obj$bsadf

# If BSADF is stored as a list/matrix in some versions:
bsadf_series <- as.numeric(unlist(bsadf_series))

# Build properly aligned dataset using internal index
results <- data.frame(
  Date = index(radf_obj$y),
  BSADF = bsadf_series
)

# ============================================================
# 8. BSADF PLOT
# ============================================================

cv95 <- cv$bsadf["95%"]

ggplot(results, aes(x = Date, y = BSADF)) +
  geom_line(color = "darkorange") +
  geom_hline(yintercept = cv95, linetype = "dashed", color = "red") +
  labs(
    title = "BSADF Sequence (MP Materials)",
    x = "Date",
    y = "BSADF Statistic"
  ) +
  theme_minimal()

# ============================================================
# 9. DATE-STAMPING OF BUBBLES (PSY METHOD)
# ============================================================

bubble_periods <- datestamp(radf_obj, cv = cv)

print(bubble_periods)

# ============================================================
# 10. OFFICIAL EXUBER VISUALIZATION (RECOMMENDED)
# ============================================================

autoplot(radf_obj, cv = cv)