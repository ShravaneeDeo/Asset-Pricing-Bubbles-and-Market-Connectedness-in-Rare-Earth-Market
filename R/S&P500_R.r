# ============================================================
# S&P 500 weekly GSADF bubble analysis
# ============================================================

source("R/00_Date_Config.r", encoding = "UTF-8")
source("R/01_Detect_Bubbles.r", encoding = "UTF-8")
source("R/02_Bubble_Detection_Pipeline.r", encoding = "UTF-8")

library(quantmod)

sp500_test <- getSymbols(
  "^GSPC",
  src = "yahoo",
  from = SAMPLE_START,
  to = SAMPLE_END,
  periodicity = "weekly",
  auto.assign = FALSE
)

head(sp500_test)
tail(sp500_test)

sp500_result <- run_bubble_pipeline(
  ticker = "^GSPC",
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
  plot_dir = "R/Figures/SP500_figures"
)

cat("\n====== S&P 500 BUBBLES ======\n")
print(sp500_result$bubbles)
cat("\nSADF:", sp500_result$radf$sadf)
cat("\nGSADF:", sp500_result$radf$gsadf, "\n")
print(sp500_result$series %>% dplyr::filter(explosive))
