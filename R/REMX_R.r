# ============================================================
# REMX BUBBLE ANALYSIS
# ============================================================

remx_result <- run_bubble_pipeline(
  ticker       = "REMX",
  years        = 10,
  frequency    = "weekly",
  window       = 5,
  persistence  = 0.8,
  min_duration = 2,
  nrep         = 2000,
  seed         = 42,
  cache_cv     = TRUE,
  save_plots   = TRUE,
  plot_dir     = "R/Figures/REMX_figures"
)

cat("\n====== BUBBLES ======\n")
print(remx_result$bubbles)

cat("\nSADF:", remx_result$radf$sadf)
cat("\nGSADF:", remx_result$radf$gsadf, "\n")


# ============================================================
# CHINA RARE EARTH ANALYSIS
# ============================================================
china_result <- run_china_rare_earth_analysis(
  file          = "Rare Earth Price Index.csv",
  date_col      = "date",
  price_col     = "Rare.Earth.Price.Index",
  start_date    = "2016-07-03",
  frequency     = "weekly",
  nrep          = 2000,
  window        = 5,
  persistence   = 0.8,
  min_duration  = 5,
  equity_ticker = "REMX"
)

cat("\n====== CHINA BUBBLES ======\n")
print(china_result$radf$bubbles)

cat("\nSADF:", china_result$radf$sadf)
cat("\nGSADF:", china_result$radf$gsadf, "\n")

dir.create("R/Figures/REMX_figures", recursive = TRUE, showWarnings = FALSE)
plot_china_rare_earth_bubbles(
  price_df    = china_result$data,
  radf_result = china_result$radf,
  save_path   = "R/Figures/REMX_figures/china_rare_earth_bubbles.png"
)

# ============================================================
# DIEBOLD-YILMAZ CAUSALITY ANALYSIS
# ============================================================

source("R/04_Causality_Pipeline.r",
       encoding = "UTF-8")

# ============================================================
# REMX — Commodity Spillover Analysis
# ============================================================

remx_dy <- run_dy_pipeline(
  commodity_df   = china_result$data,
  equity_df      = remx_result$data,
  equity_label   = "REMX",
  from           = as.Date("2016-01-01"),
  n_ahead        = 10,
  lag_max        = 2,
  rolling_window = 48,
  save_plots     = TRUE,
  plot_dir       = "R/Figures/REMX_figures"
)

cat("\n--- REMX Spillover Table ---\n")
print(round(remx_dy$static$table, 2))

cat("\n--- REMX Net Spillovers ---\n")
print(round(remx_dy$static$net, 2))

cat("\n--- REMX Total Connectedness Index ---\n")
cat(round(remx_dy$static$tci, 2), "%\n")

# ============================================================
# REMX — Bubble-Spillover Overlap Analysis
# ============================================================
source("R/07_BubbleSpillover_Overlap.R", encoding = "UTF-8")

remx_overlap <- run_bubble_spillover_overlap(
  equity_result = remx_result,
  china_result  = china_result,
  dy_result     = remx_dy,
  equity_label  = "REMX",
  save_plots    = TRUE,
  plot_dir      = "R/Figures/REMX_figures"
)