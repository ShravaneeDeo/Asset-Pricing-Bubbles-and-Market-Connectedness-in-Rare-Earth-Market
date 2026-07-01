source("c:\\Shravanee\\MS\\Thesis\\Python\\Thesis\\R\\Bubble_Detection_Pipeline.r", encoding = "UTF-8")

remx_result <- run_bubble_pipeline(
  ticker      = "REMX",
  years       = 15,
  frequency   = "weekly",
  window      = 5,
  persistence = 0.8,
  nrep        = 2000,
  seed        = 42,
  cache_cv    = TRUE
)

remx_result$bubbles
remx_result$radf$sadf
remx_result$radf$gsadf