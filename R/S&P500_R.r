# SP500 BUBBLE ANALYSIS
sp500_result <- run_bubble_pipeline(
  ticker       = "SPY",
  years        = 10,
  frequency    = "weekly",
  window       = 5,
  persistence  = 0.8,
  min_duration = 2,
  nrep         = 2000,
  seed         = 42,
  cache_cv     = TRUE
)

sp500_result$bubbles
sp500_result$radf$sadf
sp500_result$radf$gsadf

explosive_episodes <- sp500_result$series %>%
  filter(explosive == TRUE) %>%
  arrange(Date) %>%
  mutate(
    gap    = c(0, diff(as.numeric(Date))),
    new_ep = cumsum(gap > 14)
  ) %>%
  group_by(new_ep) %>%
  summarise(
    StartDate = min(Date),
    PeakDate  = Date[which.max(BSADF)],
    EndDate   = max(Date),
    Duration  = n(),
    MaxBSADF  = max(BSADF),
    .groups   = "drop"
  ) %>%
  select(-new_ep) %>%
  as.data.frame()   

cat("\n====== EXPLOSIVE EPISODES ======\n")
print(explosive_episodes)

