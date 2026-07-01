source("c:\\Shravanee\\MS\\Thesis\\Python\\Thesis\\R\\Bubble_Detection_Pipeline.r", encoding = "UTF-8")

mp_result <- run_bubble_pipeline(
  ticker      = "MP",
  years       = 5,
  frequency   = "weekly",
  window      = 5,
  persistence = 0.8,
  nrep        = 2000,
  seed        = 42,
  cache_cv    = TRUE
)

mp_result$bubbles
mp_result$radf$sadf
mp_result$radf$gsadf
