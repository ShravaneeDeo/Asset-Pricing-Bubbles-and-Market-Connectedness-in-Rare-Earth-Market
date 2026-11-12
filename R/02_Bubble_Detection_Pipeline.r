# 02. Bubble detection pipeline: fetch data, run RADF/GSADF, detect bubbles, and plot results.

library(quantmod)
library(exuber)
library(ggplot2)
library(dplyr)
library(zoo)

source("R/01_Detect_Bubbles.R", encoding = "UTF-8")

normalize_price_dates <- function(x) {
  if (inherits(x, "Date")) {
    dates <- x
  } else if (inherits(x, c("POSIXct", "POSIXlt"))) {
    dates <- as.Date(x)
  } else if (is.numeric(x)) {
    if (median(x, na.rm = TRUE) > 1000000) {
      dates <- as.Date(as.POSIXct(x, origin = "1970-01-01", tz = "UTC"))
    } else {
      dates <- as.Date(x, origin = "1970-01-01")
    }
  } else {
    dates <- as.Date(x)
  }

  if (any(is.na(dates))) {
    stop("Date conversion produced NA values.")
  }

  min_year <- as.integer(format(min(dates), "%Y"))
  max_year <- as.integer(format(max(dates), "%Y"))
  current_year <- as.integer(format(Sys.Date(), "%Y"))

  if (min_year < 1900 || max_year > current_year + 1) {
    stop(
      "Date conversion failed. Got dates from ",
      as.character(min(dates)),
      " to ",
      as.character(max(dates)),
      ". Check the Date column/index before running RADF."
    )
  }

  dates
}

# [ISS-01] 02_Bubble_Detection_Pipeline.r - Before (after original line 44):
# BS: Add a Yahoo reader that converts timestamps in the exchange time zone before extracting dates, with optional frozen inputs for reproducible checks.
fetch_yahoo_prices <- function(ticker, from, to = Sys.Date() + 1) { # ADDED
  # Yahoo timestamps must be converted in the exchange's time zone before
  # truncating to Date; quantmod's daily conversion can lose the Sydney date.
  cache_dir <- Sys.getenv("THESIS_YAHOO_CACHE", "") # ADDED
  if (nzchar(cache_dir)) { # ADDED
    cache_file <- file.path(cache_dir, paste0(gsub("\\.", "_", gsub("\\^", "", ticker)), ".json")) # ADDED
    if (!file.exists(cache_file)) stop("Missing frozen Yahoo input: ", cache_file) # ADDED
    payload <- jsonlite::fromJSON(cache_file, simplifyVector = FALSE) # ADDED
  } else { # ADDED
    url <- paste0( # ADDED
      "https://query1.finance.yahoo.com/v8/finance/chart/", URLencode(ticker, reserved = TRUE), # ADDED
      "?period1=", as.numeric(as.POSIXct(as.Date(from), tz = "UTC")), # ADDED
      "&period2=", as.numeric(as.POSIXct(as.Date(to), tz = "UTC")), "&interval=1d" # ADDED
    ) # ADDED
    payload <- jsonlite::fromJSON( # ADDED
      curl::curl(url, handle = curl::new_handle(useragent = "Mozilla/5.0")), # ADDED
      simplifyVector = FALSE # ADDED
    ) # ADDED
  } # ADDED
  if (!length(payload$chart$result)) stop("Yahoo returned no price data for ", ticker) # ADDED
  raw <- payload$chart$result[[1]] # ADDED
  exchange_tz <- raw$meta$exchangeTimezoneName # ADDED
  timestamps <- as.POSIXct(unlist(raw$timestamp), origin = "1970-01-01", tz = exchange_tz) # ADDED
  df <- data.frame( # ADDED
    Date = as.Date(timestamps, tz = exchange_tz), # ADDED
    Close = vapply(raw$indicators$quote[[1]]$close, # ADDED
                   function(x) if (is.null(x)) NA_real_ else as.numeric(x), numeric(1)) # ADDED
  ) # ADDED
  df <- df[df$Date >= as.Date(from) & df$Date < as.Date(to), ] # ADDED
  na.omit(df) # ADDED
} # ADDED

fetch_stock_data <- function(ticker,
                             years = 5,
                             frequency = c("daily", "weekly", "monthly"),
                             save_csv = TRUE,
                             save_dir = "dataset/raw") {
  frequency <- match.arg(frequency)
  from_date <- Sys.Date() - 365 * years
  # [ISS-01]/[ISS-02] 02_Bubble_Detection_Pipeline.r - Before (original lines 52-72):
  # BS: Use the exchange-local Yahoo dates and retain daily prices before weekly or monthly aggregation.
  # env <- new.env() # REMOVED
  # suppressWarnings( # REMOVED
  # getSymbols( # REMOVED
  # ticker, # REMOVED
  # src = "yahoo", # REMOVED
  # from = from_date, # REMOVED
  # env = env, # REMOVED
  # auto.assign = TRUE # REMOVED
  # ) # REMOVED
  # ) # REMOVED
  # stored_name <- ls(env)[1] # REMOVED
  # raw <- env[[stored_name]] # REMOVED
  # df <- data.frame( # REMOVED
  # Date  = as.Date(index(raw)),   # FIXED (removed normalize wrapper) # REMOVED
  # Close = as.numeric(Cl(raw)) # REMOVED
  # ) # REMOVED
  # df <- na.omit(df) # REMOVED
  df <- fetch_yahoo_prices(ticker, from = from_date) # ADDED
  daily_df <- df # ADDED

  if (frequency == "weekly") {
    df <- df %>%
      mutate(Period = as.Date(cut(Date, breaks = "week"))) %>%
      group_by(Period) %>%
      slice_tail(n = 1) %>%
      ungroup() %>%
      dplyr::select(Date, Close)   # FIXED
  } else if (frequency == "monthly") {
    df <- df %>%
      mutate(Period = as.Date(cut(Date, breaks = "month"))) %>%
      group_by(Period) %>%
      slice_tail(n = 1) %>%
      ungroup() %>%
      dplyr::select(Date, Close)   # FIXED
  }

  df$log_price  <- log(df$Close)
  df$log_return <- c(NA, diff(df$log_price))

  attr(df, "ticker") <- ticker
  # [ISS-02] 02_Bubble_Detection_Pipeline.r - Before (after original line 93):
  # BS: Carry the daily observations forward so monthly models can use the actual month-end price.
  attr(df, "daily_data") <- daily_df # ADDED

  # ---- SAVE (raw fetched data) ----
  if (save_csv) {
    dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
    file_path <- file.path(
      save_dir,
      paste0(gsub("\\.", "_", gsub("\\^", "", ticker)), "_", frequency, ".csv")
    )
    write.csv(df, file_path, row.names = FALSE)
    cat("Saved raw data to:", file_path, "\n")
  }

  df
}

choose_frequency <- function(frequency, years, max_daily_years = 8) {
  frequency <- match.arg(frequency, c("auto", "daily", "weekly", "monthly"))

  if (frequency != "auto") {
    return(frequency)
  }

  if (years > max_daily_years) {
    return("weekly")
  }

  "daily"
}

run_eda <- function(df, save_path = NULL) {
  ticker <- attr(df, "ticker")

  cat("\n--- EDA:", ticker, "---\n")
  cat("Observations:", nrow(df), "\n")
  cat("Start date  :", as.character(min(df$Date)), "\n")
  cat("End date    :", as.character(max(df$Date)), "\n")
  cat("Mean return :", mean(df$log_return, na.rm = TRUE), "\n")
  cat("Volatility  :", sd(df$log_return, na.rm = TRUE), "\n")

  p <- ggplot(df, aes(Date, Close)) +
    geom_line(color = "steelblue") +
    labs(
      title = paste("Closing Price:", ticker),
      x = NULL,
      y = "Close"
    ) +
    theme_minimal()

  print(p)

  # ---- SAVE ----
  if (!is.null(save_path)) {
    ggsave(save_path, plot = p, width = 8, height = 5, dpi = 300)
    cat("Saved EDA plot to:", save_path, "\n")
  }
}

get_radf_cv <- function(n_obs,
                        nrep = 1000,
                        seed = 42,
                        cache_cv = TRUE,
                        cache_dir = "R/cache") {
  cache_file <- file.path(
    cache_dir,
    paste0("radf_cv_n", n_obs, "_nrep", nrep, "_seed", seed, ".rds")
  )

  if (cache_cv && file.exists(cache_file)) {
    cat("Using cached RADF critical values:", cache_file, "\n")
    return(readRDS(cache_file))
  }

  set.seed(seed)
  cv <- radf_mc_cv(n = n_obs, nrep = nrep)

  if (cache_cv) {
    dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
    saveRDS(cv, cache_file)
  }

  cv
}

run_radf_test <- function(df,
                          nrep = 1000,
                          seed = 42,
                          cache_cv = TRUE,
                          cache_dir = "R/cache") {
  ticker <- attr(df, "ticker")
  y      <- na.omit(df$log_price)
  n_obs  <- length(y)

  cat("\n============\n")
  cat("SADF / GSADF:", ticker, "(T =", n_obs, ")\n")
  cat("============\n")

  radf_obj <- radf(y)

  sadf_stat  <- as.numeric(radf_obj$sadf)
  gsadf_stat <- as.numeric(radf_obj$gsadf)

  cat("SADF :", sadf_stat,  "\n")
  cat("GSADF:", gsadf_stat, "\n")

  cv <- get_radf_cv(
    n_obs     = n_obs,
    nrep      = nrep,
    seed      = seed,
    cache_cv  = cache_cv,
    cache_dir = cache_dir
  )

  # FIX: correct field names are sadf_cv and gsadf_cv, not sadf/gsadf
  sadf_cv  <- extract_cv95(cv$sadf_cv)
  gsadf_cv <- extract_cv95(cv$gsadf_cv)

  sadf_cv  <- if (length(sadf_cv))  tail(sadf_cv,  1) else NA_real_
  gsadf_cv <- if (length(gsadf_cv)) tail(gsadf_cv, 1) else NA_real_

  cat("\nSADF  95% CV:", sadf_cv)
  cat("\nGSADF 95% CV:", gsadf_cv, "\n")

  list(
    radf_obj  = radf_obj,
    cv        = cv,
    sadf      = sadf_stat,
    gsadf     = gsadf_stat,
    sadf_cv95  = sadf_cv,
    gsadf_cv95 = gsadf_cv
  )
}

plot_bubbles <- function(df, bubbles, ticker = attr(df, "ticker"), save_path = NULL) {
  p <- ggplot(df, aes(Date, Close)) +
    geom_line(color = "steelblue") +
    labs(
      title = paste("Detected Bubble Periods:", ticker),
      x = NULL,
      y = "Close"
    ) +
    theme_minimal()

  if (nrow(bubbles) > 0) {
    p <- p +
      geom_rect(
        data = bubbles,
        aes(
          xmin = StartDate,
          xmax = EndDate,
          ymin = -Inf,
          ymax = Inf
        ),
        fill = "red",
        alpha = 0.2,
        inherit.aes = FALSE
      )
  }

  print(p)

  # ---- SAVE ----
  if (!is.null(save_path)) {
    ggsave(save_path, plot = p, width = 8, height = 5, dpi = 300)
    cat("Saved bubble plot to:", save_path, "\n")
  }
}

run_bubble_pipeline <- function(ticker,
                                years = 5,
                                frequency = c("auto", "daily", "weekly", "monthly"),
                                window = 5,
                                persistence = 0.8,
                                min_duration = 2,
                                nrep = 1000,
                                seed = 42,
                                max_daily_years = 8,
                                cache_cv = TRUE,
                                cache_dir = "R/cache",
                                save_csv = TRUE,
                                save_plots = FALSE,
                                plot_dir = "R/figures") {

  frequency <- choose_frequency(
    frequency = frequency,
    years = years,
    max_daily_years = max_daily_years
  )

  if (years > max_daily_years && frequency == "daily") {
    warning(
      "Daily RADF/GSADF over long samples can be slow. Use weekly instead."
    )
  }

  cat("Data frequency:", frequency, "\n")

  if (is.null(min_duration)) {
    min_duration <- window
  }

  df <- fetch_stock_data(
    ticker,
    years     = years,
    frequency = frequency,
    save_csv  = save_csv
  )

  # ---- SAVE: build file paths if save_plots = TRUE ----
  if (save_plots) {
    dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
    ticker_clean <- gsub("\\.", "_", gsub("\\^", "", ticker))
    eda_path    <- file.path(plot_dir, paste0(ticker_clean, "_eda.png"))
    bubble_path <- file.path(plot_dir, paste0(ticker_clean, "_bubbles.png"))
  } else {
    eda_path    <- NULL
    bubble_path <- NULL
  }

  run_eda(df, save_path = eda_path)

  radf_res <- run_radf_test(
    df,
    nrep      = nrep,
    seed      = seed,
    cache_cv  = cache_cv,
    cache_dir = cache_dir
  )

  out <- detect_bubbles(
    price_df     = df,
    radf_obj     = radf_res$radf_obj,
    cv           = radf_res$cv,
    window       = window,
    persistence  = persistence,
    min_duration = min_duration
  )

  cat("\n====================\n")
  cat("BUBBLES\n")
  cat("====================\n")
  print(out$bubbles)

  plot_bubbles(df, out$bubbles, ticker = ticker, save_path = bubble_path)

  # ✅ FIX: derive explosive episodes correctly
  explosive_episodes <- out$series %>%
    dplyr::filter(explosive == TRUE)

  list(
    data               = df,
    radf               = radf_res,
    bubbles            = out$bubbles,
    explosive_episodes = explosive_episodes,
    series             = out$series,
    cv                 = radf_res$cv
  )
}
