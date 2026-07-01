source("c:\\Shravanee\\MS\\Thesis\\Python\\Thesis\\R\\Bubble_Detection_Pipeline.r", encoding = "UTF-8")

spgsci_result <- run_bubble_pipeline(
  ticker      = "GSG",
  years       = 15,
  frequency   = "weekly",
  window      = 5,
  persistence = 0.8,
  nrep        = 2000,
  seed        = 42,
  cache_cv    = TRUE
)

spgsci_result$bubbles
spgsci_result$radf$sadf
spgsci_result$radf$gsadf