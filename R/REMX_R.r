# ============================================================
# REMX + China Rare Earth
# Weekly bubble detection, monthly Granger and DY connectedness
# ============================================================

library(dplyr)

source("R/00_Date_Config.r", encoding = "UTF-8")
source("R/01_Detect_Bubbles.r", encoding = "UTF-8")
source("R/02_Bubble_Detection_Pipeline.r", encoding = "UTF-8")
source("R/03_China_RareEarth.r", encoding = "UTF-8")
source("R/04_Causality_Pipeline.r", encoding = "UTF-8")

figure_dir <- "R/Figures/REMX_figures"
dir.create(figure_dir, recursive = TRUE, showWarnings = FALSE)

remx_result <- run_bubble_pipeline(
  ticker = "REMX",
  from = sample_start_for("REMX"),
  to = SAMPLE_END,
  frequency = "weekly",
  window = 5,
  persistence = 0.8,
  min_duration = 2,
  nrep = 2000,
  seed = 42,
  cache_cv = TRUE,
  save_plots = TRUE,
  plot_dir = figure_dir
)

cat("\n====== REMX BUBBLES ======\n")
print(remx_result$bubbles)
cat("\nSADF:", remx_result$radf$sadf)
cat("\nGSADF:", remx_result$radf$gsadf, "\n")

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
  equity_ticker = "REMX"
)

cat("\n====== CHINA RARE EARTH BUBBLES ======\n")
print(china_result$radf$bubbles)
cat("\nSADF:", china_result$radf$sadf)
cat("\nGSADF:", china_result$radf$gsadf, "\n")

plot_china_rare_earth_bubbles(
  price_df = china_result$data,
  radf_result = china_result$radf,
  save_path = file.path(figure_dir, "china_rare_earth_bubbles.png")
)

remx_daily <- fetch_stock_data(
  ticker = "REMX",
  from = sample_start_for("REMX"),
  to = SAMPLE_END,
  frequency = "daily",
  save_csv = FALSE
) %>%
  transmute(Date = as.Date(Date), Close = Close) %>%
  filter(!is.na(Date), is.finite(Close), Close > 0) %>%
  arrange(Date)

cat("\n====== DAILY REMX DATA ======\n")
cat("Observations:", nrow(remx_daily), "\n")
cat("Start:", as.character(min(remx_daily$Date)), "\n")
cat("End:", as.character(max(remx_daily$Date)), "\n")

remx_dy <- run_dy_pipeline(
  commodity_df = china_result$data,
  equity_df = remx_daily,
  equity_label = "REMX",
  from = SAMPLE_START,
  to = SAMPLE_END,
  n_ahead = 10,
  lag_max = 2,
  rolling_window = 48,
  save_plots = TRUE,
  plot_dir = figure_dir
)

cat("\n====== REMX STATIC CONNECTEDNESS ======\n")
print(round(remx_dy$static$table, 2))
cat("\nTo spillovers:\n")
print(round(remx_dy$static$to, 2))
cat("\nFrom spillovers:\n")
print(round(remx_dy$static$from, 2))
cat("\nNet spillovers:\n")
print(round(remx_dy$static$net, 2))
cat("\nTotal Connectedness Index:", round(remx_dy$static$tci, 2), "%\n")
cat("Monthly observations:", nrow(remx_dy$data), "\n")
cat("Period:", as.character(min(remx_dy$data$Month)), "to",
    as.character(max(remx_dy$data$Month)), "\n")
print(head(remx_dy$data))

