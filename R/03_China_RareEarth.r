# 03. China_RareEarth
# China Rare Earth Price Index:
# EDA + RADF Bubble Detection + Granger Causality

library(readxl)
library(dplyr)
library(ggplot2)
library(exuber)
library(lmtest)

source("R/01_Detect_Bubbles.R", encoding = "UTF-8")
source("R/02_Bubble_Detection_Pipeline.R", encoding = "UTF-8")


# ============================================================
# READ CHINA RARE EARTH DATA
# ============================================================

read_china_rare_earth_prices <- function(file,
                                         date_col = "Date",
                                         price_col = "Price",
                                         sheet = 1,
                                         start_date = "2011-01-01",
                                         frequency = c("daily", "weekly", "monthly")) {

  frequency <- match.arg(frequency)

  if (grepl("\\.xlsx?$", file, ignore.case = TRUE)) {
    raw <- read_excel(file, sheet = sheet)
  } else {
    raw <- read.csv(file, stringsAsFactors = FALSE)
  }

  df <- raw %>%
    transmute(
      Date = normalize_price_dates(.data[[date_col]]),
      price = as.numeric(.data[[price_col]])
    ) %>%
    filter(!is.na(Date),
           !is.na(price),
           price > 0) %>%
    arrange(Date) %>%
    filter(Date >= as.Date(start_date))

  # [ISS-02] 03_China_RareEarth.r - Before (after original line 46):
  # BS: Retain the Chinese daily series before weekly aggregation can discard month-end observations.
  daily_df <- df # ADDED

  if (frequency == "weekly") {
    df <- df %>%
      mutate(Period = as.Date(cut(Date, breaks="week"))) %>%
      group_by(Period) %>%
      slice_tail(n=1) %>%
      ungroup() %>%
      dplyr::select(Date, price)

  } else if (frequency == "monthly") {
    df <- df %>%
      mutate(Period = as.Date(cut(Date, breaks="month"))) %>%
      group_by(Period) %>%
      slice_tail(n=1) %>%
      ungroup() %>%
      dplyr::select(Date, price)
  }

  # [ISS-02] 03_China_RareEarth.r - Before (original lines 64):
  # BS: Store the transformed series so its daily-data attribute can be attached before returning it.
  # df %>% # MODIFIED
  df <- df %>% # MODIFIED
    mutate(
      log_price = log(price),
      log_return = c(NA, diff(log_price))
    )
  # [ISS-02] 03_China_RareEarth.r - Before (after original line 68):
  # BS: Attach the original daily observations and return the series for later monthly aggregation.
  attr(df, "daily_data") <- daily_df # ADDED
  df # ADDED
}

# ============================================================
# EDA: CHINA RARE EARTH PRICE INDEX
# ============================================================

run_china_rare_earth_eda <- function(price_df,
                                     frequency = "weekly") {

  # Remove missing returns
  returns <- price_df$log_return
  returns <- returns[is.finite(returns)]

  cat("\n--- EDA: China Rare Earth Price Index ---\n")
  cat("Data frequency:", frequency, "\n")
  cat("Observations:", nrow(price_df), "\n")
  cat("Start date  :", as.character(min(price_df$Date, na.rm = TRUE)), "\n")
  cat("End date    :", as.character(max(price_df$Date, na.rm = TRUE)), "\n")
  cat("Mean return :", mean(returns, na.rm = TRUE), "\n")
  cat("Volatility  :", sd(returns, na.rm = TRUE), "\n")

  invisible(list(
    observations = nrow(price_df),
    start_date = min(price_df$Date, na.rm = TRUE),
    end_date = max(price_df$Date, na.rm = TRUE),
    mean_return = mean(returns, na.rm = TRUE),
    volatility = sd(returns, na.rm = TRUE)
  ))
}

# ============================================================
# RADF BUBBLE DETECTION
# ============================================================

run_china_rare_earth_radf <- function(price_df,
                                      nrep = 1000,
                                      seed = 42,
                                      window = 10,
                                      persistence = 0.8,
                                      min_duration = NULL,
                                      cache_cv = TRUE,
                                      cache_dir = "R/cache") {

  if (is.null(min_duration)) {
    min_duration <- window
  }

  cat("\n--- China rare earth price series ---\n")
  cat("Observations:", nrow(price_df), "\n")
  cat("Start:", as.character(min(price_df$Date)), "\n")
  cat("End:",   as.character(max(price_df$Date)), "\n")

  y <- na.omit(price_df$log_price)

  radf_obj <- radf(y)

  cv <- get_radf_cv(
    n_obs = length(y),
    nrep = nrep,
    seed = seed,
    cache_cv = cache_cv,
    cache_dir = cache_dir
  )

  sadf_stat <- as.numeric(radf_obj$sadf)
  gsadf_stat <- as.numeric(radf_obj$gsadf)

  cat("\nSADF:", sadf_stat)
  cat("\nGSADF:", gsadf_stat, "\n")

  out <- detect_bubbles(
    price_df = price_df,
    radf_obj = radf_obj,
    cv = cv,
    price_col = "price",
    date_col = "Date",
    window = window,
    persistence = persistence,
    min_duration = min_duration
  )

  cat("\n====================\n")
  cat("CHINA RARE EARTH BUBBLES\n")
  cat("====================\n")

  print(out$bubbles)

  list(
    radf_obj           = radf_obj,
    cv                 = cv,
    sadf               = sadf_stat,
    gsadf              = gsadf_stat,
    bubbles            = out$bubbles,
    explosive_episodes = out$explosive_episodes,
    series             = out$series
  )
}



# ============================================================
# GRANGER CAUSALITY
# ============================================================

run_china_granger_vs_equity <- function(price_df,
                                        equity_ticker = "LYC.AX",
                                        max_lag = 6) {

  equity <- fetch_stock_data(
    ticker = equity_ticker,
    years = 30,
    frequency = "monthly",
    save_csv = FALSE
  ) %>%
    mutate(Date = as.Date(Date))

  equity$Date <- as.Date(equity$Date)
  price_df$Date <- as.Date(price_df$Date)

  equity_monthly <- equity %>%
    transmute(
      Month = as.Date(cut(Date, "month")),
      equity_return = log_return
    )

  # [ISS-02] 03_China_RareEarth.r - Before (original lines 194):
  # BS: Calculate Granger monthly prices from daily observations when available, preserving the fallback for existing inputs.
  # commodity_monthly <- price_df %>% # MODIFIED
  commodity_daily <- attr(price_df, "daily_data") # ADDED
  if (is.null(commodity_daily)) commodity_daily <- price_df # ADDED

  commodity_monthly <- commodity_daily %>% # MODIFIED
    mutate(Month = as.Date(cut(Date, "month"))) %>%
    group_by(Month) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    transmute(
      Month,
      commodity_return = c(NA, diff(log(price)))
    )

  merged <- inner_join(
    commodity_monthly,
    equity_monthly,
    by = "Month"
  ) %>%
    na.omit()

  cat("\nMerged observations:", nrow(merged), "\n")

  for (lag in seq_len(max_lag)) {
    gt <- grangertest(
      equity_return ~ commodity_return,
      order = lag,
      data = merged
    )

    cat("\nRare earth -> Equity Lag", lag, "p=", gt$`Pr(>F)`[2])
  }

  for (lag in seq_len(max_lag)) {
    gt <- grangertest(
      commodity_return ~ equity_return,
      order = lag,
      data = merged
    )

    cat("\nEquity -> Rare earth Lag", lag, "p=", gt$`Pr(>F)`[2])
  }

  list(
    merged = merged,
    equity = equity,
    commodity = commodity_monthly
  )
}



# ============================================================
# FULL PIPELINE
# ============================================================

run_china_rare_earth_analysis <- function(file,
                                          date_col = "Date",
                                          price_col = "Price",
                                          sheet = 1,
                                          start_date = "2011-01-01",
                                          frequency = c("daily","weekly","monthly"),
                                          nrep = 1000,
                                          seed = 42,
                                          window = 10,
                                          persistence = 0.8,
                                          min_duration = NULL,
                                          equity_ticker = "LYC.AX",
                                          save_data = TRUE,
                                          data_dir = "dataset/processed") {

  frequency <- match.arg(frequency)

  price_df <- read_china_rare_earth_prices(
    file = file,
    date_col = date_col,
    price_col = price_col,
    sheet = sheet,
    start_date = start_date,
    frequency = frequency
  )

  # ---- EDA ----
  eda_result <- run_china_rare_earth_eda(
  price_df = price_df,
  frequency = frequency
)

cat("\n--- EDA: China Rare Earth Price Index ---\n")

cat("Data frequency: weekly\n")

cat(
  "Observations:",
  nrow(price_df),
  "\n"
)

cat(
  "Start date  :",
  as.character(min(price_df$Date, na.rm = TRUE)),
  "\n"
)

cat(
  "End date    :",
  as.character(max(price_df$Date, na.rm = TRUE)),
  "\n"
)

# Calculate returns
china_returns <- price_df %>%
  filter(is.finite(log_return)) %>%
  pull(log_return)

cat(
  "Mean return :",
  mean(china_returns, na.rm = TRUE),
  "\n"
)

cat(
  "Volatility  :",
  sd(china_returns, na.rm = TRUE),
  "\n"
)

  # ---- SAVE (processed/cleaned China series) ----
  if (save_data) {
    dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
    file_path <- file.path(
      data_dir,
      paste0("china_rare_earth_", frequency, "_", equity_ticker, ".csv")
    )
    write.csv(price_df, file_path, row.names = FALSE)
    cat("Saved processed China rare earth series to:", file_path, "\n")
  }

  radf_result <- run_china_rare_earth_radf(
    price_df = price_df,
    nrep = nrep,
    seed = seed,
    window = window,
    persistence = persistence,
    min_duration = min_duration
  )

  granger_result <- run_china_granger_vs_equity(
    price_df = price_df,
    equity_ticker = equity_ticker
  )

  list(
    data = price_df,
    radf = radf_result,
    granger = granger_result
  )
}



# ============================================================
# PLOTS
# ============================================================

plot_china_rare_earth_bubbles <- function(price_df, radf_result, save_path = NULL) {

  bubble_df <- radf_result$bubbles %>%
    mutate(
      StartDate = as.Date(StartDate),
      EndDate   = as.Date(EndDate)
    )

  p <- ggplot(price_df, aes(Date, price)) +
    geom_line() +
    geom_rect(
      data = bubble_df,
      aes(
        xmin = StartDate,
        xmax = EndDate,
        ymin = -Inf,
        ymax = Inf
      ),
      inherit.aes = FALSE,
      alpha = 0.2
    ) +
    labs(
      title = "Rare Earth Price Index with Bubble Periods",
      x = NULL,
      y = "Price"
    ) +
    theme_minimal()

  print(p)

  # ---- SAVE ----
  if (!is.null(save_path)) {
    ggsave(save_path, plot = p, width = 8, height = 5, dpi = 300)
    cat("Saved China rare earth bubble plot to:", save_path, "\n")
  }

  p
}



plot_normalized_comparison <- function(df1, df2, value1, value2, label1, label2, save_path = NULL) {

  normalize <- function(x) 100 * x / x[1]

  d1 <- df1 %>%
    mutate(Month = as.Date(cut(Date, "month"))) %>%
    group_by(Month) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    dplyr::select(Month, dplyr::all_of(value1))

  d2 <- df2 %>%
    mutate(Month = as.Date(cut(Date, "month"))) %>%
    group_by(Month) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    dplyr::select(Month, dplyr::all_of(value2))

  plot_df <- inner_join(d1, d2, by = "Month")
  names(plot_df)[2:3] <- c("series1", "series2")

  plot_df <- plot_df %>%
    arrange(Month) %>%
    mutate(
      series1_norm = normalize(series1),
      series2_norm = normalize(series2)
    )

  p <- ggplot(plot_df, aes(Month)) +
    geom_line(aes(y = series1_norm, colour = label1), linewidth = 0.8) +
    geom_line(aes(y = series2_norm, colour = label2), linewidth = 0.8) +
    labs(
      title = "Normalized Comparison (Base = 100)",
      y = "Index",
      x = NULL,
      colour = NULL
    ) +
    theme_minimal()

  print(p)

  # ---- SAVE ----
  if (!is.null(save_path)) {
    ggsave(save_path, plot = p, width = 8, height = 5, dpi = 300)
    cat("Saved normalized comparison plot to:", save_path, "\n")
  }

  
}

# ============================================================
# RUN EDA ONLY
# ============================================================


china_price_df <- read_china_rare_earth_prices(
  file = "Rare Earth Price Index.csv",
  date_col = "date",
  price_col = "Rare.Earth.Price.Index",
  sheet = 1,
  start_date = "2016-01-01",
  frequency = "weekly"
)

run_china_rare_earth_eda(
  price_df = china_price_df,
  frequency = "weekly"
)
