library(dplyr)
library(quantmod)
library(vars)
library(ConnectednessApproach)
library(ggplot2)
library(zoo)

source("R/00_Date_Config.R", encoding = "UTF-8")
if (!exists("fetch_yahoo_prices", mode = "function")) {
  source("R/02_Bubble_Detection_Pipeline.R", encoding = "UTF-8")
}

fetch_control_monthly <- function(ticker,
                                  from = SAMPLE_START,
                                  to = SAMPLE_END,
                                  src = "yahoo") {
  if (src == "yahoo") {
    return(fetch_yahoo_prices(ticker, from = from, to = to) %>%
      mutate(Month = as.Date(cut(Date, "month"))) %>%
      group_by(Month) %>% slice_tail(n = 1) %>% ungroup() %>% arrange(Month) %>%
      transmute(Month, return = c(NA, diff(log(Close)))) %>% na.omit())
  }
  stop("fetch_control_monthly currently supports Yahoo prices only.")
}

fetch_fred_monthly <- function(ticker,
                               from = SAMPLE_START,
                               to = SAMPLE_END) {
  suppressWarnings(getSymbols(ticker, src = "FRED"))
  raw <- get(ticker)

  data.frame(
    Date = as.Date(zoo::index(raw)),
    value = as.numeric(raw)
  ) %>%
    na.omit() %>%
    # FRED monthly observations are timestamped on the first of each month.
    # Use the first calendar day of `from` so a mid-month sample start does
    # not drop the entire first month before monthly returns are formed.
    filter(
      Date >= as.Date(format(as.Date(from), "%Y-%m-01")),
      Date <= as.Date(to)
    ) %>%
    mutate(Month = as.Date(cut(Date, "month"))) %>%
    group_by(Month) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    arrange(Month) %>%
    transmute(
      Month,
      return = c(NA, diff(log(value)))
    ) %>%
    na.omit()
}

build_dy_dataset <- function(commodity_df,
                             equity_df,
                             equity_label = "equity",
                             from = SAMPLE_START,
                             to = SAMPLE_END) {
  cat("\nDownloading control variables...\n")

  # Benchmarks are the same indices that are tested for bubbles
  # (and described in the Data chapter), not ETF proxies.
  sp500 <- fetch_control_monthly("^GSPC", from = from, to = to)
  gsci <- fetch_control_monthly("^SPGSCI", from = from, to = to)
  metals <- fetch_fred_monthly("PMETAINDEXM", from = from, to = to)

  commodity_daily <- attr(commodity_df, "daily_data")
  if (!is.null(commodity_daily)) commodity_df <- commodity_daily
  equity_daily <- attr(equity_df, "daily_data")
  if (!is.null(equity_daily)) equity_df <- equity_daily

  commodity_df <- commodity_df %>%
    filter(Date >= as.Date(from), Date <= as.Date(to))
  equity_df <- equity_df %>% filter(Date >= as.Date(from), Date <= as.Date(to))

  equity_start <- if (equity_label == "MP") {
    max(as.Date(from), as.Date("2020-11-18"))
  } else {
    max(as.Date(from), sample_start_for(equity_label))
  }
  equity_df <- equity_df %>% filter(Date >= equity_start)

  commodity_monthly <- commodity_df %>%
    mutate(Month = as.Date(cut(Date, "month"))) %>%
    group_by(Month) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    arrange(Month) %>%
    transmute(
      Month,
      commodity_ret = c(NA, diff(log(price)))
    ) %>%
    na.omit()

  equity_monthly <- equity_df %>%
    mutate(Month = as.Date(cut(Date, "month"))) %>%
    group_by(Month) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    arrange(Month) %>%
    transmute(
      Month,
      equity_ret = c(NA, diff(log(Close)))
    ) %>%
    na.omit()

  merged <- commodity_monthly %>%
    inner_join(equity_monthly, by = "Month") %>%
    inner_join(sp500 %>% rename(sp500_ret = return), by = "Month") %>%
    inner_join(gsci %>% rename(gsci_ret = return), by = "Month") %>%
    inner_join(metals %>% rename(metals_ret = return), by = "Month") %>%
    na.omit() %>%
    arrange(Month)

  names(merged)[names(merged) == "equity_ret"] <- paste0(equity_label, "_ret")

  cat(sprintf(
    "Merged dataset: %d monthly observations (%s to %s)\n",
    nrow(merged),
    format(min(merged$Month)),
    format(max(merged$Month))
  ))

  if (nrow(merged) < 40) {
    warning("Merged DY dataset is small. Consider fewer variables or a later start date.")
  }

  merged
}

choose_safe_var_lag <- function(ret_matrix, lag_max = 6, window = NULL) {
  k <- ncol(ret_matrix)

  if (!is.null(window)) {
    max_allowed <- floor((window - 2) / (k + 1))
    lag_max <- max(1, min(lag_max, max_allowed))
  }

  lag_sel <- vars::VARselect(ret_matrix, lag.max = lag_max, type = "const")
  p <- as.integer(lag_sel$selection["AIC(n)"])
  max(1, min(p, lag_max))
}

run_dy_static <- function(df,
                          n_ahead = 10,
                          lag_max = 6) {
  cat("\n============================================================\n")
  cat("DIEBOLD-YILMAZ STATIC CONNECTEDNESS\n")
  cat("============================================================\n")

  if (!"Month" %in% colnames(df)) {
    stop("Month/date column missing in DY input data.")
  }

  ret_cols <- setdiff(names(df), "Month")

  ret_data <- df %>%
    filter(!is.na(Month)) %>%
    arrange(Month) %>%
    dplyr::select(Month, all_of(ret_cols)) %>%
    na.omit()

  ret_matrix <- as.matrix(ret_data[, ret_cols])
  p <- choose_safe_var_lag(ret_matrix, lag_max = lag_max)

  cat(sprintf("Optimal VAR lag (AIC): %d\n", p))

  var_model <- vars::VAR(ret_matrix, p = p, type = "const")

  ret_zoo <- zoo::zoo(
    ret_matrix,
    order.by = as.Date(ret_data$Month)
  )

  ca <- ConnectednessApproach::ConnectednessApproach(
    ret_zoo,
    nlag = p,
    nfore = n_ahead,
    model = "VAR",
    connectedness = "Time"
  )

  var_names <- colnames(ret_matrix)
  table_num <- ca$CT[, , 1] * 100
  dimnames(table_num) <- list(var_names, var_names)

  to_sp <- setNames(as.numeric(ca$TO), var_names)
  from_sp <- setNames(as.numeric(ca$FROM), var_names)
  net_sp <- setNames(as.numeric(ca$NET), var_names)
  tci <- as.numeric(ca$TCI)

  full_table <- rbind(
    table_num,
    "To" = to_sp,
    "Net" = net_sp
  )

  full_table <- cbind(
    full_table,
    "From" = c(from_sp, tci, NA)
  )

  cat("\n")
  print(round(full_table, 2))
  cat(sprintf("\nTotal Connectedness Index = %.2f%%\n", tci))

  cat("\n--- Net Spillovers ---\n")
  for (v in var_names) {
    direction <- if (net_sp[v] > 0) "NET TRANSMITTER" else "NET RECEIVER"
    cat(sprintf("%-20s %8.2f%%   %s\n", v, net_sp[v], direction))
  }

  invisible(list(
    table = table_num,
    to = to_sp,
    from = from_sp,
    net = net_sp,
    tci = tci,
    var_model = var_model,
    ca = ca,
    p = p
  ))
}

extract_tci_series <- function(ca, dates) {
  tci <- ca$TCI

  if (zoo::is.zoo(tci)) {
    tci_data <- zoo::coredata(tci)
    return(data.frame(
      Date = as.Date(zoo::index(tci)),
      TCI = as.numeric(tci_data[, 1])
    ))
  }

  tci_num <- as.numeric(tci)
  data.frame(
    Date = as.Date(tail(dates, length(tci_num))),
    TCI = tci_num
  )
}

extract_net_series <- function(ca, dates, ret_cols) {
  net <- ca$NET

  if (is.null(net)) {
    return(NULL)
  }

  if (zoo::is.zoo(net)) {
    out <- as.data.frame(zoo::coredata(net))
    names(out) <- colnames(net)
    out$Date <- as.Date(zoo::index(net))
    return(out)
  }

  if (is.matrix(net)) {
    if (ncol(net) == length(ret_cols)) {
      out <- as.data.frame(net)
      names(out) <- ret_cols
      out$Date <- as.Date(tail(dates, nrow(out)))
      return(out)
    }

    if (nrow(net) == length(ret_cols)) {
      out <- as.data.frame(t(net))
      names(out) <- ret_cols
      out$Date <- as.Date(tail(dates, nrow(out)))
      return(out)
    }
  }

  NULL
}

run_dy_rolling <- function(df,
                           window = 36,
                           n_ahead = 10,
                           lag_max = 6,
                           step = 1,
                           save_path = NULL) {
  cat("\n============================================================\n")
  cat("DIEBOLD-YILMAZ ROLLING CONNECTEDNESS\n")
  cat("============================================================\n")

  if (!"Month" %in% colnames(df)) {
    stop("Month/date column missing in DY input data.")
  }

  ret_cols <- setdiff(names(df), "Month")

  df <- df %>%
    filter(!is.na(Month)) %>%
    arrange(Month) %>%
    dplyr::select(Month, all_of(ret_cols)) %>%
    na.omit()

  if (nrow(df) < window) {
    stop(sprintf(
      "Not enough observations (%d) for rolling window of %d months.",
      nrow(df),
      window
    ))
  }

  ret_matrix <- as.matrix(df[, ret_cols])
  p <- choose_safe_var_lag(ret_matrix, lag_max = lag_max, window = window)

  cat(sprintf("Rolling window: %d months\n", window))
  cat(sprintf("VAR lag used  : %d\n", p))
  cat(sprintf("Forecast step : %d\n", n_ahead))

  ret_zoo <- zoo::zoo(
    ret_matrix,
    order.by = as.Date(df$Month)
  )

  ca <- ConnectednessApproach::ConnectednessApproach(
    ret_zoo,
    nlag = p,
    nfore = n_ahead,
    model = "VAR",
    connectedness = "Time",
    # ConnectednessApproach's rolling implementation uses the requested
    # window.size with the VAR lag observations reserved for initialization.
    # The first-window re-estimation in the current sample matched rows 1:47
    # when window=48 and p=1; add p so the effective estimation window is 48.
    window.size = window + p
  )

  roll_df <- extract_tci_series(ca, dates = df$Month)
  net_df <- extract_net_series(ca, dates = df$Month, ret_cols = ret_cols)

  # Diagnose the package's effective first rolling-window length by
  # re-estimating the first TCI with exactly 47, 48 and 49 input rows.
  # It should now report `window` input rows; delete after one clean run.
  if (nrow(roll_df) > 0L) {
    first_tci <- roll_df$TCI[[1L]]
    candidate_n <- intersect(c(47L, 48L, 49L), seq_len(nrow(ret_zoo)))
    first_window_check <- lapply(candidate_n, function(n_obs) {
      ca_n <- ConnectednessApproach::ConnectednessApproach(
        ret_zoo[seq_len(n_obs), ],
        nlag = p,
        nfore = n_ahead,
        model = "VAR",
        connectedness = "Time"
      )
      data.frame(
        Input_rows = n_obs,
        Static_TCI = as.numeric(ca_n$TCI)[1L],
        Difference_from_first_rolling_TCI =
          abs(as.numeric(ca_n$TCI)[1L] - first_tci)
      )
    })
    first_window_check <- do.call(rbind, first_window_check)
    closest_n <- first_window_check$Input_rows[
      which.min(first_window_check$Difference_from_first_rolling_TCI)
    ]
    cat("\nFirst rolling-window re-estimation check (rows 1:n):\n")
    print(first_window_check, row.names = FALSE)
    cat(sprintf(
      "Closest match to first rolling TCI: %d input rows.\n",
      closest_n
    ))
  }

  if (!is.null(net_df)) {
    roll_df <- roll_df %>% left_join(net_df, by = "Date")
  }

  if (step > 1 && nrow(roll_df) > 0) {
    roll_df <- roll_df[seq(1, nrow(roll_df), by = step), ]
  }

  cat(sprintf("Rolling connectedness observations: %d\n", nrow(roll_df)))

  p_tci <- ggplot(roll_df, aes(Date, TCI)) +
    geom_line(color = "firebrick") +
    labs(
      title = sprintf("Rolling Total Connectedness Index (window = %d mo)", window),
      x = NULL,
      y = "TCI (%)"
    ) +
    theme_minimal()

  print(p_tci)

  if (!is.null(save_path)) {
    dir.create(dirname(save_path), recursive = TRUE, showWarnings = FALSE)
    ggsave(save_path, plot = p_tci, width = 8, height = 5, dpi = 300)
    cat("Saved rolling TCI plot to:", save_path, "\n")
  }

  invisible(list(
    data = roll_df,
    plot = p_tci,
    ca = ca,
    window = window,
    p = p
  ))
}

run_irf <- function(dy_static,
                    impulse_var = "commodity_ret",
                    response_var = NULL,
                    n_ahead = 12,
                    save_path = NULL) {
  if (is.null(response_var)) {
    all_vars <- names(dy_static$var_model$varresult)
    response_var <- all_vars[
      grepl("_ret$", all_vars) &
        !grepl("commodity|sp500|gsci|metals", all_vars)
    ][1]
  }

  cat(sprintf("\nImpulse Response: %s -> %s\n", impulse_var, response_var))

  irf_obj <- vars::irf(
    dy_static$var_model,
    impulse = impulse_var,
    response = response_var,
    n.ahead = n_ahead,
    boot = TRUE,
    runs = 500
  )

  plot(
    irf_obj,
    main = sprintf("IRF: %s shock -> %s response", impulse_var, response_var)
  )

  if (!is.null(save_path)) {
    dir.create(dirname(save_path), recursive = TRUE, showWarnings = FALSE)
    png(save_path, width = 8, height = 5, units = "in", res = 300)
    plot(irf_obj,
         main = sprintf("IRF: %s shock -> %s response", impulse_var, response_var))
    dev.off()
    cat("Saved IRF plot to:", save_path, "\n")
  }

  invisible(irf_obj)
}

run_dy_pipeline <- function(commodity_df,
                            equity_df,
                            equity_label = "equity",
                            from = SAMPLE_START,
                            to = SAMPLE_END,
                            n_ahead = 10,
                            lag_max = 6,
                            rolling_window = 36,
                            run_rolling = TRUE,
                            run_impulse_response = TRUE,
                            save_plots = FALSE,
                            plot_dir = "R/Figures") {
  if (save_plots) {
    dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
    label_clean <- gsub("[^A-Za-z0-9]+", "_", equity_label)
    rolling_path <- file.path(plot_dir, paste0(label_clean, "_rolling_tci.png"))
    irf_path <- file.path(plot_dir, paste0(label_clean, "_irf.png"))
  } else {
    rolling_path <- NULL
    irf_path <- NULL
  }

  df <- build_dy_dataset(
    commodity_df = commodity_df,
    equity_df = equity_df,
    equity_label = equity_label,
    from = from,
    to = to
  )

  dy_static <- run_dy_static(
    df,
    n_ahead = n_ahead,
    lag_max = lag_max
  )

  dy_rolling <- NULL
  if (run_rolling) {
    dy_rolling <- run_dy_rolling(
      df,
      window = rolling_window,
      n_ahead = n_ahead,
      lag_max = lag_max,
      save_path = rolling_path
    )
  }

  irf_obj <- NULL
  if (run_impulse_response) {
    irf_obj <- run_irf(dy_static, impulse_var = "commodity_ret",
                       save_path = irf_path)
  }

  list(
    data = df,
    static = dy_static,
    rolling = dy_rolling,
    irf = irf_obj
  )
}

