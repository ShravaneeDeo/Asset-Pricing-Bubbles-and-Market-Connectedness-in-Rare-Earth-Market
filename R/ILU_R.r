
# ============================================================
# ILU_R.r
# ILU.AX + China Rare Earth:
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
  "R/Figures/ILU_figures",
  recursive = TRUE,
  showWarnings = FALSE
)


# ============================================================
# 2. ILU.AX WEEKLY BUBBLE ANALYSIS
# ============================================================

ilu_result <- run_bubble_pipeline(
  ticker       = "ILU.AX",
  years        = 10,
  frequency    = "weekly",
  window       = 5,
  persistence  = 0.8,
  min_duration = 2,
  nrep         = 2000,
  seed         = 42,
  cache_cv     = TRUE,
  save_plots   = TRUE,
  plot_dir     = "R/Figures/ILU_figures"
)

cat("\n====== ILU.AX BUBBLES ======\n")
print(ilu_result$bubbles)

cat("\nSADF:", ilu_result$radf$sadf)
cat("\nGSADF:", ilu_result$radf$gsadf, "\n")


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
  equity_ticker = "ILU.AX"
)

cat("\n====== CHINA RARE EARTH BUBBLES ======\n")
print(china_result$radf$bubbles)

cat("\nSADF:", china_result$radf$sadf)
cat("\nGSADF:", china_result$radf$gsadf, "\n")


# ============================================================
# 4. CHINA RARE EARTH BUBBLE PLOT
# ============================================================

cat("\nChina data columns:\n")
print(names(china_result$data))

plot_china_rare_earth_bubbles(
  price_df    = china_result$data,
  radf_result = china_result$radf,
  save_path   = "R/Figures/ILU_figures/china_rare_earth_bubbles.png"
)


# ============================================================
# 5. FETCH DAILY ILU.AX PRICES
# Required for monthly DY returns
# ============================================================

ilu_daily_raw <- fetch_stock_data(
  ticker    = "ILU.AX",
  years     = 10,
  frequency = "daily",
  save_csv  = FALSE
)

ilu_daily <- ilu_daily_raw %>%
  dplyr::mutate(Date = as.Date(Date)) %>%
  dplyr::filter(
    !is.na(Date),
    !is.na(Close),
    is.finite(Close),
    Close > 0
  ) %>%
  dplyr::arrange(Date) %>%
  dplyr::select(Date, Close)

cat("\n====== DAILY ILU DATA ======\n")
cat("Observations:", nrow(ilu_daily), "\n")
cat("Start:", as.character(min(ilu_daily$Date)), "\n")
cat("End:", as.character(max(ilu_daily$Date)), "\n")


# ============================================================
# 6. DIEBOLD-YILMAZ CONNECTEDNESS ANALYSIS
# China and ILU daily prices -> monthly log returns
# ============================================================

ilu_dy <- run_dy_pipeline(
  commodity_df   = china_result$data,
  equity_df      = ilu_daily,
  equity_label   = "ILU.AX",
  from           = as.Date("2016-01-01"),
  n_ahead        = 10,
  lag_max        = 2,
  rolling_window = 48,
  save_plots     = TRUE,
  plot_dir       = "R/Figures/ILU_figures"
)


# ============================================================
# 7. DISPLAY DY RESULTS
# ============================================================

cat("\n========================================\n")
cat("ILU.AX — STATIC CONNECTEDNESS RESULTS\n")
cat("========================================\n")

cat("\n--- Spillover Table ---\n")
print(round(ilu_dy$static$table, 2))

cat("\n--- To Spillovers ---\n")
print(round(ilu_dy$static$to, 2))

cat("\n--- From Spillovers ---\n")
print(round(ilu_dy$static$from, 2))

cat("\n--- Net Spillovers ---\n")
print(round(ilu_dy$static$net, 2))

cat("\n--- Total Connectedness Index ---\n")
cat(round(ilu_dy$static$tci, 2), "%\n")


# ============================================================
# 8. DISPLAY MONTHLY DY DATASET
# ============================================================

cat("\n====== DY MONTHLY DATASET ======\n")

cat("Observations:", nrow(ilu_dy$data), "\n")
cat(
  "Period:",
  as.character(min(ilu_dy$data$Month)),
  "to",
  as.character(max(ilu_dy$data$Month)),
  "\n"
)

print(head(ilu_dy$data))


# ============================================================
# 9. BUBBLE-SPILLOVER OVERLAP ANALYSIS
# ============================================================

# source("R/07_BubbleSpillover_Overlap.R",
#        encoding = "UTF-8")

# ilu_intensity <- run_bubble_spillover_intensity(
#   equity_result = ilu_result,
#   china_result  = china_result,
#   dy_result     = ilu_dy,
#   equity_label  = "ILU.AX"
# )

