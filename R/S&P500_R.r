source("c:\\Shravanee\\MS\\Thesis\\Python\\Thesis\\R\\Bubble_Detection_Pipeline.r", encoding = "UTF-8")

sp500_result <- run_bubble_pipeline(
  ticker      = "SPY",
  years       = 15,
  frequency   = "weekly",
  window      = 5,
  persistence = 0.8,
  nrep        = 2000,
  seed        = 42,
  cache_cv    = TRUE
)

sp500_result$bubbles
sp500_result$radf$sadf
sp500_result$radf$gsadf