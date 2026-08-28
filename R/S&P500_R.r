# SP500 BUBBLE ANALYSIS

sp500_result <- run_bubble_pipeline(
  ticker       = "^GSPC",
  years        = 10,
  frequency    = "weekly",
  window       = 5,
  persistence  = 0.8,
  min_duration = 2,
  nrep         = 2000,
  seed         = 42,
  cache_cv     = TRUE,
  save_plots   = TRUE,
  plot_dir     = "R/Figures/SP500_figures"
)

# Bubble episodes detected by GSADF
sp500_result$bubbles

# Full SADF and GSADF statistics
sp500_result$radf$sadf
sp500_result$radf$gsadf

# All explosive episodes before minimum duration filtering
sp500_result$explosive_episodes