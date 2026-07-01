source("c:\\Shravanee\\MS\\Thesis\\Python\\Thesis\\R\\Bubble_Detection_Pipeline.r", encoding = "UTF-8")

lyc_result <- run_bubble_pipeline(
  ticker      = "LYC.AX",
  years       = 10,
  frequency   = "weekly",
  window      = 5,
  persistence = 0.8,
  nrep        = 2000,
  seed        = 42,
  cache_cv    = TRUE
)

lyc_result$bubbles
lyc_result$radf$sadf
lyc_result$radf$gsadf

source("c:\\Shravanee\\MS\\Thesis\\Python\\Thesis\\R\\China_RareEarth.r", encoding = "UTF-8")

china_result <- run_china_rare_earth_analysis(
  file = "C:\\Shravanee\\MS\\Thesis\\Python\\Thesis\\Rare Earth Price Index.csv",
  date_col = "date",
  price_col = "Rare.Earth.Price.Index",
  start_date = "2016-07-03",
  frequency = "weekly",
  nrep = 2000,
  window = 5,
  persistence = 0.8,
  min_duration = 5,
  equity_ticker = "LYC.AX"
)

china_result$radf$bubbles
china_result$radf$sadf
china_result$radf$gsadf