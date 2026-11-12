
# ============================================================
# LYC_R.r
# LYC.AX + China Rare Earth:
# Weekly Bubble Detection
# Monthly Granger Causality
# Monthly Diebold-Yilmaz Connectedness
# ============================================================

library(dplyr)

# ============================================================
# 1. LOAD PIPELINES
# ============================================================

source("R/01_Detect_Bubbles.R", encoding = "UTF-8")
source("R/02_Bubble_Detection_Pipeline.R", encoding = "UTF-8")
source("R/03_China_RareEarth.r", encoding = "UTF-8")
source("R/04_Causality_Pipeline.r", encoding = "UTF-8")

dir.create(
  "R/Figures/LYC_figures",
  recursive = TRUE,
  showWarnings = FALSE
)

# ============================================================
# 2. LYC.AX WEEKLY BUBBLE ANALYSIS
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
  cache_cv     = TRUE,
  save_plots   = TRUE,
  plot_dir     = "R/Figures/LYC_figures"
)

cat("\n====== LYC.AX BUBBLES ======\n")
print(lyc_result$bubbles)

cat("\nSADF:", lyc_result$radf$sadf)
cat("\nGSADF:", lyc_result$radf$gsadf, "\n")

# ============================================================
# 3. CHINA RARE EARTH WEEKLY BUBBLE ANALYSIS
# ============================================================

china_result <- run_china_rare_earth_analysis(
  file          = "Rare Earth Price Index.csv",
  date_col      = "date",
  price_col     = "Rare.Earth.Price.Index",
  start_date    = "2016-07-03",
  frequency     = "weekly",
  nrep          = 2000,
  seed          = 42,
  window        = 5,
  persistence   = 0.8,
  min_duration  = 2,
  equity_ticker = "LYC.AX"
)

cat("\n====== CHINA RARE EARTH BUBBLES ======\n")
print(china_result$radf$bubbles)

cat("\nSADF:", china_result$radf$sadf)
cat("\nGSADF:", china_result$radf$gsadf, "\n")

# ============================================================
# 4. CHINA RARE EARTH BUBBLE PLOT
# ============================================================

plot_china_rare_earth_bubbles(
  price_df    = china_result$data,
  radf_result = china_result$radf,
  save_path   = "R/Figures/LYC_figures/china_rare_earth_bubbles.png"
)

# ============================================================
# 5. FETCH DAILY LYC.AX PRICES
# Required for monthly DY returns
# ============================================================

lyc_daily_raw <- fetch_stock_data(
  ticker    = "LYC.AX",
  years     = 10,
  frequency = "daily",
  save_csv  = FALSE
)

lyc_daily <- lyc_daily_raw %>%
  dplyr::mutate(Date = as.Date(Date)) %>%
  dplyr::filter(
    !is.na(Date),
    !is.na(Close),
    is.finite(Close),
    Close > 0
  ) %>%
  dplyr::arrange(Date) %>%
  dplyr::select(Date, Close)

cat("\n====== DAILY LYC DATA ======\n")
cat("Observations:", nrow(lyc_daily), "\n")
cat("Start:", as.character(min(lyc_daily$Date)), "\n")
cat("End:", as.character(max(lyc_daily$Date)), "\n")

# ============================================================
# 6. DIEBOLD-YILMAZ CONNECTEDNESS ANALYSIS
# China and LYC daily prices -> monthly log returns
# ============================================================

lyc_dy <- run_dy_pipeline(
  commodity_df   = china_result$data,
  equity_df      = lyc_daily,
  equity_label   = "LYC.AX",
  from           = as.Date("2016-01-01"),
  n_ahead        = 10,
  lag_max        = 2,
  rolling_window = 48,
  save_plots     = TRUE,
  plot_dir       = "R/Figures/LYC_figures"
)

# ============================================================
# 7. DISPLAY DY RESULTS
# ============================================================

cat("\n========================================\n")
cat("LYC.AX — STATIC CONNECTEDNESS RESULTS\n")
cat("========================================\n")

cat("\n--- Spillover Table ---\n")
print(round(lyc_dy$static$table, 2))

cat("\n--- To Spillovers ---\n")
print(round(lyc_dy$static$to, 2))

cat("\n--- From Spillovers ---\n")
print(round(lyc_dy$static$from, 2))

cat("\n--- Net Spillovers ---\n")
print(round(lyc_dy$static$net, 2))

cat("\n--- Total Connectedness Index ---\n")
cat(round(lyc_dy$static$tci, 2), "%\n")

# ============================================================
# 8. DISPLAY MONTHLY DY DATASET
# ============================================================

cat("\n====== DY MONTHLY DATASET ======\n")

cat("Observations:", nrow(lyc_dy$data), "\n")
cat(
  "Period:",
  as.character(min(lyc_dy$data$Month)),
  "to",
  as.character(max(lyc_dy$data$Month)),
  "\n"
)

print(head(lyc_dy$data))
