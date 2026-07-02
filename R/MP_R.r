# ============================================================
# MP BUBBLE ANALYSIS
# ============================================================

mp_result <- run_bubble_pipeline(
  ticker       = "MP",
  years        = 5,
  frequency    = "weekly",
  window       = 5,
  persistence  = 0.8,
  min_duration = 2,
  nrep         = 2000,
  seed         = 42,
  cache_cv     = TRUE
)

cat("\n====== BUBBLES ======\n")
print(mp_result$bubbles)

cat("\nSADF:", mp_result$radf$sadf)
cat("\nGSADF:", mp_result$radf$gsadf, "\n")


# ============================================================
# CHINA RARE EARTH ANALYSIS
# ============================================================

china_result <- run_china_rare_earth_analysis(
  file          = "C:\\Shravanee\\MS\\Thesis\\Python\\Thesis\\Rare Earth Price Index.csv",
  date_col      = "date",
  price_col     = "Rare.Earth.Price.Index",
  start_date    = "2021-07-03",
  frequency     = "weekly",
  nrep          = 2000,
  window        = 5,
  persistence   = 0.8,
  min_duration  = 5,
  equity_ticker = "MP"
)

cat("\n====== CHINA BUBBLES ======\n")
print(china_result$radf$bubbles)

cat("\nSADF:", china_result$radf$sadf)
cat("\nGSADF:", china_result$radf$gsadf, "\n")


# ============================================================
# DIEBOLD-YILMAZ CAUSALITY ANALYSIS
# Requires: china_result, lyc_result, remx_result
# ============================================================

source("c:\\Shravanee\\MS\\Thesis\\Python\\Thesis\\R\\Causality_Pipeline.r",
       encoding = "UTF-8")

# ============================================================
# REMX — Commodity Spillover Analysis
# ============================================================

mp_dy <- run_dy_pipeline(
  commodity_df   = china_result$data,
  equity_df      = mp_result$data,
  equity_label   = "MP",
  from           = as.Date("2021-01-01"),
  n_ahead        = 10,
  rolling_window = 36
)

cat("\n--- MP Spillover Table ---\n")
print(round(mp_dy$static$table, 2))

cat("\n--- MP Net Spillovers ---\n")
print(round(mp_dy$static$net, 2))

cat("\n--- MP Total Connectedness Index ---\n")
cat(round(mp_dy$static$tci, 2), "%\n")