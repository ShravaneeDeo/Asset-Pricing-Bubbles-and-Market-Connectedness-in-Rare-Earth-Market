source("c:\\Shravanee\\MS\\Thesis\\Python\\Thesis\\R\\Bubble_Detection_Pipeline.r", encoding = "UTF-8")

ilu_result <- run_bubble_pipeline(
  ticker      = "ILU.AX",
  years       = 15,
  frequency   = "weekly",
  window      = 1,
  persistence = 0.8,
  nrep        = 2000,
  seed        = 42,
  cache_cv    = TRUE
)

ilu_result$bubbles
ilu_result$radf$sadf
ilu_result$radf$gsadf