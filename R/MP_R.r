# ============================================================
# MP_R.r
# MP Materials + China Rare Earth:
# Weekly Bubble Detection
# Monthly Granger Causality
# Monthly Diebold-Yilmaz Connectedness
# ============================================================

library(dplyr)

source("R/00_Date_Config.r", encoding = "UTF-8")
source("R/01_Detect_Bubbles.r", encoding = "UTF-8")
source("R/02_Bubble_Detection_Pipeline.r", encoding = "UTF-8")
source("R/03_China_RareEarth.r", encoding = "UTF-8")
source("R/04_Causality_Pipeline.r", encoding = "UTF-8")

dir.create("R/Figures/MP_figures", recursive = TRUE, showWarnings = FALSE)

mp_result <- run_bubble_pipeline(
  ticker = "MP",
  from = sample_start_for("MP"),
  to = SAMPLE_END,
  frequency = "weekly",
  window = 5,
  persistence = 0.8,
  min_duration = 2,
  nrep = 2000,
  seed = 42,
  cache_cv = TRUE,
  save_csv = TRUE,
  save_plots = TRUE,
  plot_dir = "R/Figures/MP_figures"
)

cat("\n====== MP BUBBLES ======\n")
print(mp_result$bubbles)
cat("\nSADF:", mp_result$radf$sadf)
cat("\nGSADF:", mp_result$radf$gsadf, "\n")

china_result <- run_china_rare_earth_analysis(
  file = "Rare Earth Price Index.csv",
  date_col = "date",
  price_col = "Rare.Earth.Price.Index",
  start_date = SAMPLE_START,
  end_date = SAMPLE_END,
  frequency = "weekly",
  nrep = 2000,
  seed = 42,
  window = 5,
  persistence = 0.8,
  min_duration = 2,
  equity_ticker = "MP"
)

cat("\n====== CHINA RARE EARTH BUBBLES ======\n")
print(china_result$radf$bubbles)
cat("\nSADF:", china_result$radf$sadf)
cat("\nGSADF:", china_result$radf$gsadf, "\n")

plot_china_rare_earth_bubbles(
  price_df = china_result$data,
  radf_result = china_result$radf,
  save_path = "R/Figures/MP_figures/china_rare_earth_bubbles.png"
)

mp_daily <- fetch_stock_data(
  ticker = "MP",
  from = sample_start_for("MP"),
  to = SAMPLE_END,
  frequency = "daily",
  save_csv = FALSE
) %>%
  transmute(Date = as.Date(Date), Close = Close) %>%
  filter(!is.na(Date), is.finite(Close), Close > 0) %>%
  arrange(Date)

cat("\n====== DAILY MP DATA ======\n")
cat("Observations:", nrow(mp_daily), "\n")
cat("Start:", as.character(min(mp_daily$Date)), "\n")
cat("End:", as.character(max(mp_daily$Date)), "\n")

source("R/02_Bubble_Detection_Pipeline.r", encoding = "UTF-8")

mp_dy <- run_dy_pipeline(
  commodity_df = china_result$data,
  equity_df = mp_daily,
  equity_label = "MP",
  from = SAMPLE_START,
  to = SAMPLE_END,
  n_ahead = 10,
  lag_max = 2,
  rolling_window = 48,
  save_plots = TRUE,
  plot_dir = "R/Figures/MP_figures"
)

cat("\n========================================\n")
cat("MP — STATIC CONNECTEDNESS RESULTS\n")
cat("========================================\n")
cat("\n--- Spillover Table ---\n")
print(round(mp_dy$static$table, 2))
cat("\n--- To Spillovers ---\n")
print(round(mp_dy$static$to, 2))
cat("\n--- From Spillovers ---\n")
print(round(mp_dy$static$from, 2))
cat("\n--- Net Spillovers ---\n")
print(round(mp_dy$static$net, 2))
cat("\n--- Total Connectedness Index ---\n")
cat(round(mp_dy$static$tci, 2), "%\n")
cat("\n====== DY MONTHLY DATASET ======\n")
cat("Observations:", nrow(mp_dy$data), "\n")
cat("Period:", as.character(min(mp_dy$data$Month)), "to",
    as.character(max(mp_dy$data$Month)), "\n")
print(head(mp_dy$data))
