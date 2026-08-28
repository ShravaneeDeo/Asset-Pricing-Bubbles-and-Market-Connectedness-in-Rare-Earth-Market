# ============================================================
# ILU.AX BUBBLE ANALYSIS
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
  plot_dir = "R/Figures/ILU_figures"
)

cat("\n====== BUBBLES ======\n")
print(ilu_result$bubbles)

cat("\nSADF:", ilu_result$radf$sadf)
cat("\nGSADF:", ilu_result$radf$gsadf, "\n")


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
  equity_ticker = "ILU.AX"
)

cat("\n====== CHINA BUBBLES ======\n")
print(china_result$radf$bubbles)

cat("\nSADF:", china_result$radf$sadf)
cat("\nGSADF:", china_result$radf$gsadf, "\n")

dir.create("R/Figures/ILU_figures", recursive = TRUE, showWarnings = FALSE)
plot_china_rare_earth_bubbles(
  price_df    = china_result$data,
  radf_result = china_result$radf,
  save_path   = "R/Figures/ILU_figures/china_rare_earth_bubbles.png"
)

# ============================================================
# DIEBOLD-YILMAZ CAUSALITY ANALYSIS
# Requires: china_result, lyc_result, remx_result
# ============================================================

source("R/04_Causality_Pipeline.r",
       encoding = "UTF-8")

# ============================================================
# ILU — Commodity Spillover Analysis
# ============================================================

ilu_dy <- run_dy_pipeline(
  commodity_df   = china_result$data,
  equity_df      = ilu_result$data,
  equity_label   = "ILU.AX",
  from           = as.Date("2016-01-01"),
  n_ahead        = 10,
  lag_max        = 2,
  rolling_window = 48,
  save_plots   = TRUE, 
  plot_dir = "R/Figures/ILU_figures"
)

cat("\n--- ILU.AX Spillover Table ---\n")
print(round(ilu_dy$static$table, 2))

cat("\n--- ILU.AX Net Spillovers ---\n")
print(round(ilu_dy$static$net, 2))

cat("\n--- ILU.AX Total Connectedness Index ---\n")
cat(round(ilu_dy$static$tci, 2), "%\n")

# ============================================================
# ILU — Bubble-Spillover Overlap Analysis
# ============================================================
source("R/07_BubbleSpillover_Overlap.R", encoding = "UTF-8")

ilu_overlap <- run_bubble_spillover_overlap(
  equity_result = ilu_result,
  china_result  = china_result,
  dy_result     = ilu_dy,
  equity_label  = "ILU.AX",
  save_plots    = TRUE,
  plot_dir      = "R/Figures/ILU_figures"
)