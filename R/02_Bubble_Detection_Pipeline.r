library(quantmod)
library(exuber)
library(ggplot2)
library(dplyr)
library(zoo)

source("R/01_Detect_Bubbles.R", encoding = "UTF-8")
config_file <- if (file.exists("R/00_Date_Config.R")) {
  "R/00_Date_Config.R"
} else {
  "R/00_Config.R"
}
source(config_file, encoding = "UTF-8")

# ------------------------------------------------------------
# Date handling
# ------------------------------------------------------------

normalize_price_dates <- function(x, ticker = NULL) {
  # Use the exchange's local calendar date when converting timestamps.
  tz <- if (!is.null(ticker) && grepl("\\.AX$", ticker)) {
    "Australia/Sydney"
  } else {
    "Asia/Shanghai"
  }

  if (inherits(x, "Date")) {
    dates <- x
  } else if (inherits(x, c("POSIXct", "POSIXlt"))) {
    dates <- as.Date(x, tz = tz)
  } else if (is.numeric(x)) {
    x_finite <- x[is.finite(x)]

    if (!length(x_finite)) {
      stop("Numeric date vector has no finite values.")
    } else if (median(x_finite) > 1000000) {
      dates <- as.Date(
        as.POSIXct(x, origin = "1970-01-01", tz = "UTC"),
        tz = tz
      )
    } else {
      dates <- as.Date(x, origin = "1970-01-01")
    }
  } else {
    dates <- as.Date(x)
  }

  if (anyNA(dates)) {
    stop("Date conversion produced NA values.")
  }

  min_year <- as.integer(format(min(dates), "%Y"))
  max_year <- as.integer(format(max(dates), "%Y"))
  current_year <- as.integer(format(Sys.Date(), "%Y"))

  if (min_year < 1900 || max_year > current_year + 1) {
    stop(
      "Date conversion failed. Got dates from ",
      as.character(min(dates)), " to ", as.character(max(dates)),
      ". Check the Date column/index."
    )
  }

  dates
}

# ASX daily cash-market observations must have weekday dates.
assert_weekday_dates <- function(dates, ticker) {
  n_weekend <- sum(as.POSIXlt(dates)$wday %in% c(0L, 6L))

  if (n_weekend > 0L) {
    stop(sprintf(
      "%s: %d weekend-dated bars after exchange-timezone conversion.",
      ticker, n_weekend
    ), call. = FALSE)
  }

  invisible(dates)
}

# ------------------------------------------------------------
# Raw daily price cache
# ------------------------------------------------------------

raw_cache_path <- function(ticker, save_dir = RAW_DATA_DIR) {
  ticker_file <- gsub("\\.", "_", gsub("\\^", "", ticker))

  suffix <- if (grepl("\\.AX$", ticker)) {
    "_daily_raw_exchange_tz.csv"
  } else {
    "_daily_raw.csv"
  }

  file.path(save_dir, paste0(ticker_file, suffix))
}

# A cache is usable only if it spans the requested window (to within a week).
cache_covers <- function(df, from, to, tol = 7) {
  nrow(df) > 0 &&
    min(df$Date) <= from + tol &&
    max(df$Date) >= to - tol
}

# Read cached data when it covers the window; otherwise download and cache it.
load_daily_prices <- function(ticker,
                              from = sample_start_for(ticker),
                              to = SAMPLE_END,
                              use_cached_raw = USE_CACHED_RAW,
                              save_dir = RAW_DATA_DIR) {
  from <- as.Date(from)
  to <- as.Date(to)

  if (is.na(from) || is.na(to) || from > to) {
    stop("Invalid date range for ", ticker, ".")
  }

  is_asx <- grepl("\\.AX$", ticker)
  cache_file <- raw_cache_path(ticker, save_dir)
  df <- NULL

  if (use_cached_raw && file.exists(cache_file)) {
    df <- read.csv(cache_file, stringsAsFactors = FALSE)
    df$Date <- as.Date(df$Date)

    if (is_asx) {
      assert_weekday_dates(df$Date, ticker)
    }

    if (!cache_covers(df, from, to)) {
      message(sprintf(
        "%s: cached data (%s to %s) do not cover %s to %s; downloading again.",
        ticker, min(df$Date), max(df$Date), from, to
      ))
      df <- NULL
    }
  }

  if (is.null(df)) {
    if (is_asx) {
      # Convert Yahoo timestamps to the exchange-local date before removing time.
      period1 <- as.integer(as.POSIXct(from, tz = "UTC"))
      period2 <- as.integer(as.POSIXct(to + 1, tz = "UTC"))
      symbol_url <- utils::URLencode(ticker, reserved = TRUE)

      url <- paste0(
        "https://query1.finance.yahoo.com/v8/finance/chart/",
        symbol_url,
        "?period1=", period1,
        "&period2=", period2,
        "&interval=1d&events=history&includeAdjustedClose=true"
      )

      response <- tryCatch(
        curl::curl_fetch_memory(
          url,
          handle = curl::new_handle(useragent = "Mozilla/5.0")
        ),
        error = function(e) {
          stop(
            "Yahoo download failed for ", ticker, ": ",
            conditionMessage(e), call. = FALSE
          )
        }
      )

      if (response$status_code < 200L || response$status_code >= 300L) {
        stop("Yahoo returned HTTP ", response$status_code, " for ", ticker, ".")
      }

      payload <- jsonlite::fromJSON(
        rawToChar(response$content),
        simplifyVector = FALSE
      )
      chart <- payload$chart

      if (is.null(chart)) {
        stop("Yahoo returned an invalid chart response for ", ticker, ".")
      }

      if (!is.null(chart$error)) {
        yahoo_message <- chart$error$description

        if (is.null(yahoo_message) || !nzchar(yahoo_message)) {
          yahoo_message <- chart$error$code
        }

        if (is.null(yahoo_message) || !nzchar(yahoo_message)) {
          yahoo_message <- "unspecified Yahoo chart API error"
        }

        stop("Yahoo chart API error for ", ticker, ": ", yahoo_message)
      }

      if (is.null(chart$result) || length(chart$result) == 0L) {
        stop("Yahoo returned no observations for ", ticker, ".")
      }

      result <- chart$result[[1L]]

      if (is.null(result$timestamp) ||
          is.null(result$indicators$quote[[1L]]$close)) {
        stop("Yahoo response is missing timestamps or closes for ", ticker, ".")
      }

      exchange_tz <- result$meta$exchangeTimezoneName

      if (is.null(exchange_tz) || !nzchar(exchange_tz)) {
        stop("Yahoo did not provide an exchange timezone for ", ticker, ".")
      }

      timestamp_values <- as.numeric(unlist(result$timestamp, use.names = FALSE))
      close_raw <- result$indicators$quote[[1L]]$close

      close_values <- vapply(
        close_raw,
        function(value) {
          if (is.null(value) || !length(value)) {
            NA_real_
          } else {
            as.numeric(value[[1L]])
          }
        },
        numeric(1)
      )

      if (length(timestamp_values) != length(close_values)) {
        stop("Yahoo returned mismatched timestamp and close arrays for ", ticker, ".")
      }

      timestamp_utc <- as.POSIXct(
        timestamp_values,
        origin = "1970-01-01",
        tz = "UTC"
      )

      df <- data.frame(
        Date = as.Date(timestamp_utc, tz = exchange_tz),
        Close = close_values
      )
    } else {
      raw <- tryCatch(
        suppressWarnings(quantmod::getSymbols(
          ticker,
          src = "yahoo",
          from = from,
          to = to + 1,
          auto.assign = FALSE
        )),
        error = function(e) {
          stop(
            "Yahoo download failed for ", ticker, ": ",
            conditionMessage(e), call. = FALSE
          )
        }
      )

      if (is.null(raw) || NROW(raw) == 0L) {
        stop(
          "Yahoo returned no observations for ", ticker,
          " in the requested window."
        )
      }

      df <- data.frame(
        Date = normalize_price_dates(zoo::index(raw), ticker = ticker),
        Close = as.numeric(quantmod::Cl(raw))
      )
    }

    df <- df %>%
      filter(
        !is.na(Date),
        is.finite(Close),
        Close > 0,
        Date >= from,
        Date <= to
      ) %>%
      arrange(Date)

    if (is_asx) {
      assert_weekday_dates(df$Date, ticker)
    }

    if (use_cached_raw) {
      dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)
      write.csv(df, cache_file, row.names = FALSE)
    }
  }

  df %>%
    filter(
      !is.na(Date),
      is.finite(Close),
      Close > 0,
      Date >= from,
      Date <= to
    ) %>%
    arrange(Date)
}

fetch_yahoo_prices <- function(ticker,
                               from,
                               to = SAMPLE_END,
                               use_cached_raw = USE_CACHED_RAW,
                               save_dir = RAW_DATA_DIR) {
  load_daily_prices(
    ticker,
    from = from,
    to = to,
    use_cached_raw = use_cached_raw,
    save_dir = save_dir
  )
}

fetch_stock_data <- function(ticker,
                             from = sample_start_for(ticker),
                             to = SAMPLE_END,
                             frequency = c("daily", "weekly", "monthly"),
                             save_csv = TRUE,
                             save_dir = RAW_DATA_DIR,
                             use_cached_raw = USE_CACHED_RAW) {
  frequency <- match.arg(frequency)

  daily_df <- load_daily_prices(
    ticker,
    from = from,
    to = to,
    use_cached_raw = use_cached_raw,
    save_dir = save_dir
  )

  df <- daily_df

  if (frequency == "weekly") {
    df <- df %>%
      mutate(Period = as.Date(cut(Date, breaks = "week"))) %>%
      group_by(Period) %>%
      slice_max(Date, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      dplyr::select(Date, Close)
  } else if (frequency == "monthly") {
    df <- df %>%
      mutate(Period = as.Date(cut(Date, breaks = "month"))) %>%
      group_by(Period) %>%
      slice_max(Date, n = 1, with_ties = FALSE) %>%
      ungroup() %>%
      dplyr::select(Date, Close)
  }

  df$log_price <- log(df$Close)
  df$log_return <- c(NA, diff(df$log_price))

  attr(df, "ticker") <- ticker
  attr(df, "daily_data") <- daily_df

  if (save_csv) {
    ticker_file <- gsub("\\.", "_", gsub("\\^", "", ticker))
    dir.create(save_dir, recursive = TRUE, showWarnings = FALSE)

    write.csv(
      df,
      file.path(save_dir, paste0(ticker_file, "_", frequency, ".csv")),
      row.names = FALSE
    )
  }

  df
}

choose_frequency <- function(frequency,
                             from,
                             to,
                             max_daily_years = 8) {
  frequency <- match.arg(
    frequency,
    c("auto", "daily", "weekly", "monthly")
  )

  if (frequency != "auto") {
    return(frequency)
  }

  if (as.numeric(as.Date(to) - as.Date(from)) / 365.25 > max_daily_years) {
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
  y <- na.omit(df$log_price)
  n_obs <- length(y)

  cat("\n============\n")
  cat("SADF / GSADF:", ticker, "(T =", n_obs, ")\n")
  cat("============\n")

  radf_obj <- radf(y)

  sadf_stat <- as.numeric(radf_obj$sadf)
  gsadf_stat <- as.numeric(radf_obj$gsadf)

  cat("SADF :", sadf_stat, "\n")
  cat("GSADF:", gsadf_stat, "\n")

  cv <- get_radf_cv(
    n_obs = n_obs,
    nrep = nrep,
    seed = seed,
    cache_cv = cache_cv,
    cache_dir = cache_dir
  )

  sadf_cv <- extract_cv95(cv$sadf)
  gsadf_cv <- extract_cv95(cv$gsadf)

  sadf_cv <- if (length(sadf_cv)) tail(sadf_cv, 1) else NA_real_
  gsadf_cv <- if (length(gsadf_cv)) tail(gsadf_cv, 1) else NA_real_

  cat("\nSADF 95% CV :", sadf_cv)
  cat("\nGSADF 95% CV:", gsadf_cv, "\n")

  list(
    radf_obj = radf_obj,
    cv = cv,
    sadf = sadf_stat,
    gsadf = gsadf_stat,
    sadf_cv95 = sadf_cv,
    gsadf_cv95 = gsadf_cv
  )
}

plot_bubbles <- function(df,
                         bubbles,
                         ticker = attr(df, "ticker"),
                         save_path = NULL) {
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

  if (!is.null(save_path)) {
    ggsave(save_path, plot = p, width = 8, height = 5, dpi = 300)
    cat("Saved bubble plot to:", save_path, "\n")
  }
}

run_bubble_pipeline <- function(ticker,
                                from = sample_start_for(ticker),
                                to = SAMPLE_END,
                                frequency = c("auto", "daily", "weekly", "monthly"),
                                window = 10,
                                persistence = 0.8,
                                min_duration = NULL,
                                nrep = 1000,
                                seed = 42,
                                max_daily_years = 8,
                                cache_cv = TRUE,
                                cache_dir = "R/cache",
                                save_csv = TRUE,
                                save_plots = FALSE,
                                plot_dir = "R/Figures") {
  frequency <- choose_frequency(
    frequency = frequency,
    from = from,
    to = to,
    max_daily_years = max_daily_years
  )

  if (as.numeric(as.Date(to) - as.Date(from)) / 365.25 > max_daily_years &&
      frequency == "daily") {
    warning(
      "Daily RADF/GSADF over long samples can be very slow or memory-heavy. ",
      "Use frequency = 'weekly' for a faster long-horizon run."
    )
  }

  cat("Data frequency:", frequency, "\n")

  if (is.null(min_duration)) {
    min_duration <- window
  }

  df <- fetch_stock_data(
    ticker,
    from = from,
    to = to,
    frequency = frequency,
    save_csv = save_csv
  )

  if (save_plots) {
    dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
    ticker_clean <- gsub("\\.", "_", gsub("\\^", "", ticker))
    eda_path <- file.path(plot_dir, paste0(ticker_clean, "_eda.png"))
    bubble_path <- file.path(plot_dir, paste0(ticker_clean, "_bubbles.png"))
  } else {
    eda_path <- NULL
    bubble_path <- NULL
  }

  run_eda(df, save_path = eda_path)

  radf_res <- run_radf_test(
    df,
    nrep = nrep,
    seed = seed,
    cache_cv = cache_cv,
    cache_dir = cache_dir
  )

  out <- detect_bubbles(
    price_df = df,
    radf_obj = radf_res$radf_obj,
    cv = radf_res$cv,
    window = window,
    persistence = persistence,
    min_duration = min_duration
  )

  cat("\n====================\n")
  cat("BUBBLES\n")
  cat("====================\n")
  print(out$bubbles)

  plot_bubbles(df, out$bubbles, ticker = ticker, save_path = bubble_path)

  list(
    data = df,
    radf = radf_res,
    bubbles = out$bubbles,
    series = out$series,
    bubbles_ungated = out$bubbles_ungated,
    gsadf_reject = out$gsadf_reject
  )
}
