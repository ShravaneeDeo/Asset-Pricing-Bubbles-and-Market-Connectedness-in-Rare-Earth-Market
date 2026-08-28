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
  cache_cv     = TRUE,
  save_plots   = TRUE,
  plot_dir     = "R/Figures/MP_figures"
)

cat("\n====== BUBBLES ======\n")
print(mp_result$bubbles)

cat("\nSADF:", mp_result$radf$sadf)
cat("\nGSADF:", mp_result$radf$gsadf, "\n")


# ============================================================
# CHINA RARE EARTH ANALYSIS
# ============================================================
china_result <- run_china_rare_earth_analysis(
  file          = "Rare Earth Price Index.csv",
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

dir.create("R/Figures/MP_figures", recursive = TRUE, showWarnings = FALSE)
plot_china_rare_earth_bubbles(
  price_df    = china_result$data,
  radf_result = china_result$radf,
  save_path   = "R/Figures/MP_figures/china_rare_earth_bubbles.png"
)

# ============================================================
# DIEBOLD-YILMAZ CAUSALITY ANALYSIS
# ============================================================

source("R/04_Causality_Pipeline.r",
       encoding = "UTF-8")

# ============================================================
# MP — Commodity Spillover Analysis
# ============================================================

mp_dy <- run_dy_pipeline(
  commodity_df   = china_result$data,
  equity_df      = mp_result$data,
  equity_label   = "MP",
  from           = as.Date("2021-01-01"),
  n_ahead        = 10,
  lag_max        = 2,
  rolling_window = 48,
  save_plots     = TRUE,
  plot_dir       = "R/Figures/MP_figures"
)

cat("\n--- MP Spillover Table ---\n")
print(round(mp_dy$static$table, 2))

cat("\n--- MP Net Spillovers ---\n")
print(round(mp_dy$static$net, 2))

cat("\n--- MP Total Connectedness Index ---\n")
cat(round(mp_dy$static$tci, 2), "%\n")

# ============================================================
# MP — Bubble-Spillover Overlap Analysis
# ============================================================
source("R/07_BubbleSpillover_Overlap.R", encoding = "UTF-8")

mp_overlap <- run_bubble_spillover_overlap(
  equity_result = mp_result,
  china_result  = china_result,
  dy_result     = mp_dy,
  equity_label  = "MP",
  save_plots    = TRUE,
  plot_dir      = "R/Figures/MP_figures"
)