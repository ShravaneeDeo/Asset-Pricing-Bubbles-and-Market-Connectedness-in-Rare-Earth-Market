library(readxl)
library(dplyr)
library(ggplot2)
library(exuber)
library(lmtest)

source("R/01_Detect_Bubbles.R", encoding = "UTF-8")
source("R/02_Bubble_Detection_Pipeline.R", encoding = "UTF-8")
source("R/00_Date_Config.R", encoding = "UTF-8")

read_china_rare_earth_prices <- function(file,
                                         date_col = "Date",
                                         price_col = "Price",
                                         sheet = 1,
                                         start_date = SAMPLE_START,
                                         end_date = SAMPLE_END,
                                         frequency = c("daily", "weekly", "monthly")) {
  frequency <- match.arg(frequency)

  if (grepl("\\.xlsx?$", file, ignore.case = TRUE)) {
    raw <- read_excel(file, sheet = sheet)
  } else {
    raw <- read.csv(file, stringsAsFactors = FALSE)
  }

  if (!all(c(date_col, price_col) %in% names(raw))) {
    stop(
      "Could not find date_col and price_col in the file. Available columns are:\n",
      paste(names(raw), collapse = ", ")
    )
  }

  df <- raw %>%
    transmute(
      Date = normalize_price_dates(.data[[date_col]]),
      price = as.numeric(.data[[price_col]])
    ) %>%
    filter(!is.na(Date), !is.na(price), price > 0) %>%
    arrange(Date) %>%
    filter(Date >= as.Date(start_date), Date <= as.Date(end_date))

  daily_df <- df

  if (frequency == "weekly") {
    df <- df %>%
      mutate(Period = as.Date(cut(Date, breaks = "week"))) %>%
      group_by(Period) %>%
      slice_tail(n = 1) %>%
      ungroup() %>%
      dplyr::select(Date, price)
  } else if (frequency == "monthly") {
    df <- df %>%
      mutate(Period = as.Date(cut(Date, breaks = "month"))) %>%
      group_by(Period) %>%
      slice_tail(n = 1) %>%
      ungroup() %>%
      dplyr::select(Date, price)
  }

  df <- df %>%
    mutate(
      log_price = log(price),
      log_return = c(NA, diff(log_price))
    )

  attr(df, "ticker") <- "China rare earth price"
  attr(df, "daily_data") <- daily_df
  attr(df, "frequency") <- frequency
  df
}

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
  cat("Start date  :", as.character(min(price_df$Date)), "\n")
  cat("End date    :", as.character(max(price_df$Date)), "\n")
  cat("Mean return :", mean(price_df$log_return, na.rm = TRUE), "\n")
  cat("Volatility  :", sd(price_df$log_return, na.rm = TRUE), "\n")

  y <- na.omit(price_df$log_price)
  n_obs <- length(y)

  radf_obj <- radf(y)
  cv <- get_radf_cv(
    n_obs = n_obs,
    nrep = nrep,
    seed = seed,
    cache_cv = cache_cv,
    cache_dir = cache_dir
  )

  sadf_stat <- as.numeric(radf_obj$sadf)
  gsadf_stat <- as.numeric(radf_obj$gsadf)
  sadf_cv <- tail(extract_cv95(cv$sadf), 1)
  gsadf_cv <- tail(extract_cv95(cv$gsadf), 1)

  cat("\nSADF :", sadf_stat, "\n")
  cat("GSADF:", gsadf_stat, "\n")
  cat("SADF 95% CV :", sadf_cv, "\n")
  cat("GSADF 95% CV:", gsadf_cv, "\n")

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
    radf_obj = radf_obj,
    cv = cv,
    sadf = sadf_stat,
    gsadf = gsadf_stat,
    sadf_cv95 = sadf_cv,
    gsadf_cv95 = gsadf_cv,
    bubbles = out$bubbles,
    series = out$series
  )
}

run_china_granger_vs_equity <- function(price_df,
                                        equity_ticker = "LYC.AX",
                                        max_lag = 6,
                                        from = SAMPLE_START,
                                        to = SAMPLE_END) {
  # Use the listing date for later-listed equities such as MP. For MP this is
  # 2020-11-18; the weekly bubble sample separately starts on 2020-11-20.
  equity_from <- max(as.Date(from), listing_date_for(equity_ticker))

  equity_daily <- fetch_stock_data(
    ticker = equity_ticker,
    from = equity_from,
    to = to,
    frequency = "daily",
    save_csv = FALSE
  )

  # Month-end prices are the last available daily close in each calendar
  # month. The first listing month has no previous-month return and drops out.
  equity_monthly <- equity_daily %>%
    filter(Date >= equity_from, Date <= as.Date(to)) %>%
    mutate(Month = as.Date(cut(Date, breaks = "month"))) %>%
    group_by(Month) %>%
    slice_max(order_by = Date, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    arrange(Month) %>%
    transmute(
      Month,
      equity_return = c(NA_real_, diff(log(Close)))
    ) %>%
    na.omit()

  # The China price reader stores the filtered daily observations in this
  # attribute even when the bubble analysis itself uses weekly data.
  commodity_daily <- attr(price_df, "daily_data")
  if (is.null(commodity_daily) || !is.data.frame(commodity_daily)) {
    if (!identical(attr(price_df, "frequency"), "daily")) {
      stop(
        "Daily China observations are required for Granger testing. ",
        "Pass the result from read_china_rare_earth_prices() so its daily_data is available."
      )
    }
    commodity_daily <- price_df
  }
  commodity_daily <- commodity_daily %>%
    filter(Date >= as.Date(from), Date <= as.Date(to))
  if (nrow(commodity_daily) == 0L) {
    stop("No daily China price observations fall within the requested Granger window.")
  }

  commodity_monthly <- commodity_daily %>%
    mutate(Period = as.Date(cut(Date, breaks = "month"))) %>%
    group_by(Period) %>%
    slice_max(order_by = Date, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    arrange(Period) %>%
    transmute(
      Month = Period,
      commodity_return = c(NA_real_, diff(log(price)))
    ) %>%
    na.omit()

  cat(sprintf(
    "China month-end prices: selected from daily observations (%s to %s).\n",
    as.character(min(commodity_daily$Date)),
    as.character(max(commodity_daily$Date))
  ))
  cat(sprintf(
    "%s daily price cutoff: %s (listing date: %s).\n",
    equity_ticker,
    as.character(equity_from),
    as.character(listing_date_for(equity_ticker))
  ))

  merged <- inner_join(commodity_monthly, equity_monthly, by = "Month") %>%
    na.omit()

  cat(sprintf("\nMerged monthly returns: %d observations\n", nrow(merged)))

  if (nrow(merged) <= max_lag + 2) {
    warning(
      "Not enough overlapping monthly observations for Granger causality. ",
      "Skipping Granger tests."
    )
    return(merged)
  }

  cat("\n--- China rare earth returns -> equity returns ---\n")
  for (lag in seq_len(max_lag)) {
    gt <- grangertest(equity_return ~ commodity_return, order = lag, data = merged)
    cat(sprintf(
      "Lag %d: F = %.3f, p = %.4f %s\n",
      lag,
      gt$F[2],
      gt$`Pr(>F)`[2],
      ifelse(gt$`Pr(>F)`[2] < 0.05, "**", "")
    ))
  }

  cat("\n--- Equity returns -> China rare earth returns ---\n")
  for (lag in seq_len(max_lag)) {
    gt <- grangertest(commodity_return ~ equity_return, order = lag, data = merged)
    cat(sprintf(
      "Lag %d: F = %.3f, p = %.4f %s\n",
      lag,
      gt$F[2],
      gt$`Pr(>F)`[2],
      ifelse(gt$`Pr(>F)`[2] < 0.05, "**", "")
    ))
  }

  merged
}

run_china_rare_earth_analysis <- function(file,
                                          date_col = "Date",
                                          price_col = "Price",
                                          sheet = 1,
                                          start_date = SAMPLE_START,
                                          end_date = SAMPLE_END,
                                          frequency = c("daily", "weekly", "monthly"),
                                          nrep = 1000,
                                          seed = 42,
                                          window = 10,
                                          persistence = 0.8,
                                          min_duration = NULL,
                                          equity_ticker = "LYC.AX") {
  frequency <- match.arg(frequency)

  price_df <- read_china_rare_earth_prices(
    file = file,
    date_col = date_col,
    price_col = price_col,
    sheet = sheet,
    start_date = start_date,
    end_date = end_date,
    frequency = frequency
  )

  radf_result <- run_china_rare_earth_radf(
    price_df = price_df,
    nrep = nrep,
    seed = seed,
    window = window,
    persistence = persistence,
    min_duration = min_duration
  )

  granger_data <- run_china_granger_vs_equity(
    price_df = price_df,
    equity_ticker = equity_ticker,
    from = start_date,
    to = end_date
  )

  print(
    ggplot(price_df, aes(Date, price)) +
      geom_line(colour = "steelblue", linewidth = 0.7) +
      labs(
        title = "China Rare Earth Price Series",
        x = NULL,
        y = "Price"
      ) +
      theme_minimal()
  )

  list(
    data = price_df,
    radf = radf_result,
    granger_data = granger_data
  )
}

plot_china_rare_earth_bubbles <- function(price_df, radf_result, save_path = NULL) {
  bubble_df <- radf_result$bubbles
  p <- ggplot(price_df, aes(Date, price)) +
    geom_line(colour = "steelblue", linewidth = 0.7) +
    labs(title = "Rare Earth Price Index with Bubble Periods",
         x = NULL, y = "Price") +
    theme_minimal()

  if (!is.null(bubble_df) && nrow(bubble_df) > 0) {
    p <- p + geom_rect(
      data = bubble_df,
      aes(xmin = StartDate, xmax = EndDate, ymin = -Inf, ymax = Inf),
      inherit.aes = FALSE, fill = "red", alpha = 0.2
    )
  }

  print(p)
  if (!is.null(save_path)) {
    dir.create(dirname(save_path), recursive = TRUE, showWarnings = FALSE)
    ggsave(save_path, plot = p, width = 8, height = 5, dpi = 300)
    cat("Saved China rare earth bubble plot to:", save_path, "\n")
  }
  invisible(p)
}
