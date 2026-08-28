# SPGSCI / COMMODITY INDEX BUBBLE ANALYSIS

gsci_result <- run_bubble_pipeline(
  ticker       = "^SPGSCI",
  years        = 10,
  frequency    = "weekly",
  window       = 5,
  persistence  = 0.8,
  min_duration = 2,
  nrep         = 2000,
  seed         = 42,
  cache_cv     = TRUE,
  save_plots   = TRUE,
  plot_dir     = "R/Figures/SPGSCI_figures"
)

# Detected bubble episodes
gsci_result$bubbles

# SADF and GSADF statistics
gsci_result$radf$sadf
gsci_result$radf$gsadf

# All explosive episodes before minimum-duration filtering
gsci_result$explosive_episodes