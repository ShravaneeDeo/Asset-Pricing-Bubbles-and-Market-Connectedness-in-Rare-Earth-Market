# ============================================================
# S&P GSCI weekly GSADF bubble analysis
# ============================================================

source("R/00_Date_Config.r", encoding = "UTF-8")
source("R/01_Detect_Bubbles.r", encoding = "UTF-8")
source("R/02_Bubble_Detection_Pipeline.r", encoding = "UTF-8")

gsci_result <- run_bubble_pipeline(
  ticker = "^SPGSCI",
  from = SAMPLE_START,
  to = SAMPLE_END,
  frequency = "weekly",
  window = 5,
  persistence = 0.8,
  min_duration = 2,
  nrep = 2000,
  seed = 42,
  cache_cv = TRUE,
  save_plots = TRUE,
  plot_dir = "R/Figures/SPGSCI_figures"
)

cat("\n====== S&P GSCI BUBBLES ======\n")
print(gsci_result$bubbles)
cat("\nSADF:", gsci_result$radf$sadf)
cat("\nGSADF:", gsci_result$radf$gsadf, "\n")
print(gsci_result$series %>% dplyr::filter(explosive))
