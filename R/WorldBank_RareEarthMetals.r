library(readxl)
library(dplyr)
library(ggplot2)
library(exuber)
library(lmtest)
library(quantmod)

source("R/Detect_Bubbles.R", encoding = "UTF-8")

wb_url <- paste0(
  "https://thedocs.worldbank.org/en/doc/",
  "5d903e848db1d1b83e0ec8f744e55570-0350012021/",
  "related/CMO-Historical-Data-Monthly.xlsx"
)

wb_fallback_urls <- c(
  wb_url,
  paste0(
    "https://thedocs.worldbank.org/en/doc/",
    "18675f1d1639c7a34d463f59255d1b8a-0050012024/",
    "related/CMO-Historical-Data-Monthly.xlsx"
  )
)

parse_wb_dates <- function(x) {
  if (inherits(x, "Date")) {
    return(x)
  }

  if (inherits(x, c("POSIXct", "POSIXlt"))) {
    return(as.Date(x))
  }

  if (is.numeric(x)) {
    return(as.Date(x, origin = "1899-12-30"))
  }

  x_chr <- trimws(as.character(x))
  dates <- rep(as.Date(NA), length(x_chr))

  ym_idx <- grepl("^\\d{4}M\\d{2}$", x_chr)
  dates[ym_idx] <- as.Date(paste0(
    substr(x_chr[ym_idx], 1, 4),
    "-",
    substr(x_chr[ym_idx], 6, 7),
    "-01"
  ))

  iso_idx <- is.na(dates) & grepl("^\\d{4}-\\d{2}-\\d{2}$", x_chr)
  dates[iso_idx] <- as.Date(x_chr[iso_idx])

  excel_idx <- is.na(dates) & grepl("^\\d+(\\.\\d+)?$", x_chr)
  dates[excel_idx] <- as.Date(as.numeric(x_chr[excel_idx]), origin = "1899-12-30")

  fallback_idx <- is.na(dates)
  dates[fallback_idx] <- suppressWarnings(as.Date(x_chr[fallback_idx]))

  dates
}

download_world_bank_pinksheet <- function(urls = wb_fallback_urls) {
  wb_file <- tempfile(fileext = ".xlsx")

  for (url in urls) {
    cat("Downloading World Bank Pink Sheet...\n")
    cat(url, "\n")

    download_ok <- tryCatch({
      utils::download.file(
        url = url,
        destfile = wb_file,
        mode = "wb",
        quiet = FALSE
      )
      TRUE
    }, error = function(e) {
      message("Download failed: ", conditionMessage(e))
      FALSE
    })

    if (download_ok && file.exists(wb_file) && file.info(wb_file)$size > 0) {
      return(wb_file)
    }
  }

  stop(
    "Download failed for all known World Bank Pink Sheet URLs. ",
    "Open https://www.worldbank.org/en/research/commodity-markets, ",
    "download Monthly prices (XLS), and pass the local file to ",
    "read_world_bank_monthly_prices()."
  )
}

read_world_bank_monthly_prices <- function(wb_file) {
  sheet_name <- "Monthly Prices"

  if (!sheet_name %in% excel_sheets(wb_file)) {
    stop("Could not find sheet 'Monthly Prices' in the World Bank workbook.")
  }

  read_excel(wb_file, sheet = sheet_name, skip = 4)
}

find_commodity_column <- function(wb_raw,
                                  manual_col = NULL,
                                  commodity_pattern = paste(
                                    "rare",
                                    "earth",
                                    "lanthanum",
                                    "cerium",
                                    "neodymium",
                                    "praseodymium",
                                    "ndpr",
                                    "lanthan",
                                    "ree",
                                    sep = "|"
                                  )) {
  if (!is.null(manual_col)) {
    if (!manual_col %in% colnames(wb_raw)) {
      stop("manual_col was not found in the World Bank data.")
    }
    return(manual_col)
  }

  matches <- colnames(wb_raw)[grepl(
    commodity_pattern,
    colnames(wb_raw),
    ignore.case = TRUE
  )]

  cat("\nCommodity column matches:\n")
  print(matches)

  if (!length(matches)) {
    cat("\nNo rare-earth column was found automatically.\n")
    cat("Available columns:\n")
    print(colnames(wb_raw))
    stop("Set manual_col to the commodity/proxy column you want to use.")
  }

  matches[1]
}

clean_world_bank_series <- function(wb_raw,
                                    manual_col = NULL,
                                    start_date = "2011-01-01") {
  date_col <- colnames(wb_raw)[1]
  price_col <- find_commodity_column(wb_raw, manual_col = manual_col)

  cat(sprintf("\nUsing commodity column: %s\n", price_col))
  cat(sprintf("Using date column     : %s\n", date_col))

  wb_clean <- wb_raw %>%
    select(date_raw = all_of(date_col), price = all_of(price_col)) %>%
    mutate(
      Date = parse_wb_dates(date_raw),
      price = as.numeric(price)
    ) %>%
    filter(!is.na(Date), !is.na(price), price > 0) %>%
    arrange(Date) %>%
    mutate(
      log_price = log(price),
      log_return = c(NA, diff(log_price))
    )

  wb_panel <- wb_clean %>%
    filter(Date >= as.Date(start_date))

  attr(wb_panel, "commodity_col") <- price_col

  cat(sprintf("\nClean monthly series: %d observations\n", nrow(wb_panel)))
  cat(sprintf(
    "Date range          : %s to %s\n",
    min(wb_panel$Date),
    max(wb_panel$Date)
  ))

  wb_panel
}

get_cached_radf_cv <- function(n_obs,
                               nrep = 2000,
                               seed = 42,
                               cache_dir = "R/cache") {
  cache_file <- file.path(
    cache_dir,
    paste0("wb_radf_cv_n", n_obs, "_nrep", nrep, "_seed", seed, ".rds")
  )

  if (file.exists(cache_file)) {
    cat("Using cached RADF critical values:", cache_file, "\n")
    return(readRDS(cache_file))
  }

  set.seed(seed)
  cv <- radf_mc_cv(n = n_obs, nrep = nrep)

  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(cv, cache_file)

  cv
}

run_world_bank_radf <- function(wb_panel,
                                nrep = 2000,
                                seed = 42,
                                window = 3,
                                persistence = 0.8,
                                min_duration = 3) {
  commodity_col <- attr(wb_panel, "commodity_col")
  y <- na.omit(wb_panel$log_price)
  n_obs <- length(y)

  if (n_obs < 50) {
    stop("Too few monthly observations for GSADF.")
  }

  cat(sprintf("\nGSADF on %s: T = %d\n", commodity_col, n_obs))

  radf_obj <- radf(y)
  cv <- get_cached_radf_cv(n_obs = n_obs, nrep = nrep, seed = seed)

  sadf_cv <- tail(extract_cv95(cv$sadf), 1)
  gsadf_cv <- tail(extract_cv95(cv$gsadf), 1)
  sadf_stat <- as.numeric(radf_obj$sadf)
  gsadf_stat <- as.numeric(radf_obj$gsadf)

  cat("SADF :", sadf_stat, "\n")
  cat("GSADF:", gsadf_stat, "\n")
  cat(sprintf("SADF  95%% CV: %.4f\n", sadf_cv))
  cat(sprintf("GSADF 95%% CV: %.4f\n", gsadf_cv))

  bubbles <- data.frame()
  bubble_series <- NULL

  if (gsadf_stat > gsadf_cv) {
    cat("Result: reject H0; explosive behavior detected.\n")

    out <- detect_bubbles(
      price_df = wb_panel,
      radf_obj = radf_obj,
      cv = cv,
      date_col = "Date",
      price_col = "price",
      window = window,
      persistence = persistence,
      min_duration = min_duration
    )

    bubbles <- out$bubbles
    bubble_series <- out$series

    cat("\n====== COMMODITY BUBBLE EPISODES ======\n")
    print(bubbles)
  } else {
    cat("Result: cannot reject H0.\n")
  }

  list(
    radf_obj = radf_obj,
    cv = cv,
    sadf = sadf_stat,
    gsadf = gsadf_stat,
    sadf_cv95 = sadf_cv,
    gsadf_cv95 = gsadf_cv,
    bubbles = bubbles,
    series = bubble_series
  )
}

fetch_monthly_equity <- function(ticker, from = "2011-01-01") {
  env <- new.env()

  getSymbols(
    ticker,
    src = "yahoo",
    from = as.Date(from),
    env = env,
    auto.assign = TRUE
  )

  raw <- env[[ticker]]

  data.frame(
    Date = as.Date(index(raw)),
    Close = as.numeric(Cl(raw))
  ) %>%
    na.omit() %>%
    mutate(Period = as.Date(cut(Date, "month"))) %>%
    group_by(Period) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    transmute(
      Date = Period,
      Close = Close,
      log_price = log(Close),
      log_return = c(NA, diff(log_price))
    )
}

run_granger_tests <- function(wb_panel,
                              equity_monthly,
                              max_lag = 6) {
  merged <- inner_join(
    wb_panel %>%
      select(Date, log_return) %>%
      rename(commodity_return = log_return),
    equity_monthly %>%
      select(Date, log_return) %>%
      rename(equity_return = log_return),
    by = "Date"
  ) %>%
    na.omit()

  cat(sprintf("\nMerged monthly returns: %d observations\n", nrow(merged)))
  cat(sprintf(
    "Date range            : %s to %s\n",
    min(merged$Date),
    max(merged$Date)
  ))

  cat("\n--- Commodity returns -> equity returns ---\n")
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

  cat("\n--- Equity returns -> commodity returns ---\n")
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

plot_world_bank_results <- function(wb_panel, radf_result) {
  commodity_col <- attr(wb_panel, "commodity_col")

  price_plot <- ggplot(wb_panel, aes(Date, price)) +
    geom_line(colour = "steelblue", linewidth = 0.7) +
    labs(
      title = sprintf("World Bank - %s (Monthly)", commodity_col),
      y = "Price (USD)",
      x = NULL
    ) +
    theme_minimal()

  print(price_plot)

  if (!is.null(radf_result$series)) {
    bsadf_plot <- ggplot(radf_result$series, aes(Date, BSADF)) +
      geom_line(colour = "darkorange", linewidth = 0.7) +
      geom_line(aes(y = CV95), colour = "red", linetype = "dashed") +
      labs(
        title = sprintf("BSADF - %s (Monthly)", commodity_col),
        y = "BSADF",
        x = NULL
      ) +
      theme_minimal()

    print(bsadf_plot)
  }
}

run_world_bank_rare_earth_analysis <- function(manual_col = NULL,
                                               equity_ticker = "LYC.AX",
                                               start_date = "2011-01-01",
                                               nrep = 2000,
                                               seed = 42,
                                               bubble_window = 3,
                                               persistence = 0.8,
                                               min_duration = 3,
                                               max_granger_lag = 6) {
  wb_file <- download_world_bank_pinksheet()
  wb_raw <- read_world_bank_monthly_prices(wb_file)

  wb_panel <- clean_world_bank_series(
    wb_raw,
    manual_col = manual_col,
    start_date = start_date
  )

  cat("\nEDA:\n")
  cat("Mean return:", mean(wb_panel$log_return, na.rm = TRUE), "\n")
  cat("Volatility :", sd(wb_panel$log_return, na.rm = TRUE), "\n")

  radf_result <- run_world_bank_radf(
    wb_panel,
    nrep = nrep,
    seed = seed,
    window = bubble_window,
    persistence = persistence,
    min_duration = min_duration
  )

  equity_monthly <- fetch_monthly_equity(equity_ticker, from = start_date)
  granger_data <- run_granger_tests(
    wb_panel,
    equity_monthly,
    max_lag = max_granger_lag
  )

  plot_world_bank_results(wb_panel, radf_result)

  list(
    commodity = wb_panel,
    radf = radf_result,
    equity = equity_monthly,
    granger_data = granger_data
  )
}

# Example:
# wb_result <- run_world_bank_rare_earth_analysis(
#   manual_col = NULL,
#   equity_ticker = "LYC.AX",
#   start_date = "2011-01-01",
#   nrep = 2000
# )
