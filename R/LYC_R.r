# ============================================================
# LYC.AX BUBBLE ANALYSIS
# ============================================================

lyc_result <- run_bubble_pipeline(
  ticker       = "LYC.AX",
  years        = 10,
  frequency    = "weekly",
  window       = 5,
  persistence  = 0.8,
  min_duration = 2,
  nrep         = 2000,
  seed         = 42,
  cache_cv     = TRUE
)

cat("\n====== BUBBLES ======\n")
print(lyc_result$bubbles)

cat("\nSADF:", lyc_result$radf$sadf)
cat("\nGSADF:", lyc_result$radf$gsadf, "\n")


# ============================================================
# CHINA RARE EARTH ANALYSIS
# ============================================================

china_result <- run_china_rare_earth_analysis(
  file          = "C:\\Shravanee\\MS\\Thesis\\Python\\Thesis\\Rare Earth Price Index.csv",
  date_col      = "date",
  price_col     = "Rare.Earth.Price.Index",
  start_date    = "2016-07-03",
  frequency     = "weekly",
  nrep          = 2000,
  window        = 5,
  persistence   = 0.8,
  min_duration  = 5,
  equity_ticker = "LYC.AX"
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
# LYC.AX — Commodity Spillover Analysis
# ============================================================

lyc_dy <- run_dy_pipeline(
  commodity_df   = china_result$data,
  equity_df      = lyc_result$data,
  equity_label   = "LYC",
  from           = as.Date("2016-01-01"),
  n_ahead        = 10,
  rolling_window = 36
)

cat("\n--- LYC Spillover Table ---\n")
print(round(lyc_dy$static$table, 2))

cat("\n--- LYC Net Spillovers ---\n")
print(round(lyc_dy$static$net, 2))

cat("\n--- LYC Total Connectedness Index ---\n")
cat(round(lyc_dy$static$tci, 2), "%\n")

