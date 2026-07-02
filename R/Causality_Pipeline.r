# ============================================================
# Causality_Pipeline.R
#
# Diebold-Yilmaz (2012) Spillover / Connectedness Framework
#
# System variables (monthly returns):
#   1. commodity_ret  — China Rare Earth Price Index
#   2. equity_ret     — Target equity (LYC.AX or REMX)
#   3. sp500_ret      — S&P 500 (SPY) — broad equity control
#   4. gsci_ret       — S&P GSCI (GSG) — broad commodity control
#   5. metals_ret     — World Bank Industrial Metals (FRED)
#
# References:
#   Diebold & Yilmaz (2009) Economic Journal
#   Diebold & Yilmaz (2012) International Journal of Forecasting
#   Song, Bouri et al. (2021) Resources Policy
# ============================================================

library(dplyr)
library(quantmod)
library(vars)
library(ConnectednessApproach)
library(ggplot2)
library(zoo)

# ============================================================
# 1. DOWNLOAD CONTROL VARIABLES
# ============================================================

fetch_control_monthly <- function(ticker,
                                  from = as.Date("2016-01-01"),
                                  src  = "yahoo") {

  env <- new.env()
  suppressWarnings(
    getSymbols(ticker, src = src,
               from = from, env = env,
               auto.assign = TRUE)
  )

  stored <- ls(env)[1]
  raw    <- env[[stored]]

  data.frame(
    Date  = as.Date(index(raw)),
    Close = as.numeric(Cl(raw))
  ) %>%
    na.omit() %>%
    mutate(Month = as.Date(cut(Date, "month"))) %>%
    group_by(Month) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    arrange(Month) %>%
    transmute(
      Month,
      return = c(NA, diff(log(Close)))
    ) %>%
    na.omit()
}

fetch_fred_monthly <- function(ticker,
                               from = as.Date("2016-01-01")) {

  suppressWarnings(getSymbols(ticker, src = "FRED"))
  raw <- get(ticker)

  data.frame(
    Date  = as.Date(index(raw)),
    value = as.numeric(raw)
  ) %>%
    na.omit() %>%
    filter(Date >= from) %>%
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

# ============================================================
# 2. BUILD UNIFIED MONTHLY DATASET
# ============================================================

build_dy_dataset <- function(commodity_df,
                              equity_df,
                              equity_label = "equity",
                              from         = as.Date("2016-01-01")) {

  cat("\nDownloading control variables...\n")

  sp500  <- fetch_control_monthly("SPY",         from = from)
  gsci   <- fetch_control_monthly("GSG",         from = from)
  metals <- fetch_fred_monthly("PMETAINDEXM",    from = from)

  # Align commodity to monthly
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

  # Align equity to monthly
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

  # Merge all five series
  merged <- commodity_monthly %>%
    inner_join(equity_monthly,                  by = "Month") %>%
    inner_join(sp500  %>% rename(sp500_ret  = return), by = "Month") %>%
    inner_join(gsci   %>% rename(gsci_ret   = return), by = "Month") %>%
    inner_join(metals %>% rename(metals_ret = return), by = "Month") %>%
    na.omit() %>%
    arrange(Month)

  cat(sprintf("Merged dataset: %d monthly observations (%s to %s)\n",
              nrow(merged),
              format(min(merged$Month)),
              format(max(merged$Month))))

  # Rename equity column to the actual ticker label
  names(merged)[names(merged) == "equity_ret"] <- paste0(equity_label, "_ret")

  merged
}

# ============================================================
# 3. STATIC DIEBOLD-YILMAZ SPILLOVER TABLE
# ============================================================

run_dy_static <- function(df,
                           n_ahead    = 10,
                           lag_max    = 6) {

  cat("\n============================================================\n")
  cat("DIEBOLD-YILMAZ STATIC SPILLOVER TABLE\n")
  cat("============================================================\n")

  # Extract return columns (all except Month)
  ret_cols <- setdiff(names(df), "Month")
  ret_data <- df[, ret_cols]

  # Lag selection
  lag_sel <- vars::VARselect(ret_data, lag.max = lag_max, type = "const")
  p <- as.integer(lag_sel$selection["AIC(n)"])
  cat(sprintf("Optimal VAR lag (AIC): %d\n", p))

  # Fit VAR
  var_model <- vars::VAR(ret_data, p = p, type = "const")

  # Generalised FEVD (ordering-invariant)
  fevd_obj <- vars::fevd(var_model, n.ahead = n_ahead)

  # Build spillover table from FEVD
  K     <- length(ret_cols)
  table <- matrix(0, nrow = K, ncol = K,
                  dimnames = list(ret_cols, ret_cols))

  for (i in seq_len(K)) {
    # Average FEVD across forecast horizons
    avg_fevd <- colMeans(fevd_obj[[i]])
    table[i, ] <- avg_fevd * 100   # express as %
  }

  # From spillovers (row sums excluding own)
  from_sp <- rowSums(table) - diag(table)

  # To spillovers (col sums excluding own)
  to_sp <- colSums(table) - diag(table)

  # Net spillovers
  net_sp <- to_sp - from_sp

  # Total connectedness index
  tci <- sum(from_sp) / K

  # Append summary rows/cols
  full_table <- rbind(table,
                      "To"   = to_sp,
                      "Net"  = net_sp)
  full_table <- cbind(full_table,
                      "From" = c(from_sp, sum(from_sp) / K, NA))

  cat("\nSpillover Table (%, H =", n_ahead, "steps):\n")
  print(round(full_table, 2))

  cat(sprintf("\nTotal Connectedness Index (TCI): %.2f%%\n", tci))

  cat("\n--- Transmitter / Receiver Classification ---\n")
  for (v in ret_cols) {
    direction <- if (net_sp[v] > 0) "NET TRANSMITTER" else "NET RECEIVER"
    cat(sprintf("  %-20s Net = %+.2f%%  (%s)\n",
                v, net_sp[v], direction))
  }

  list(
    table    = table,
    to       = to_sp,
    from     = from_sp,
    net      = net_sp,
    tci      = tci,
    var_model = var_model,
    p        = p
  )
}

# ============================================================
# 4. ROLLING WINDOW DY (DYNAMIC CONNECTEDNESS)
# ============================================================

run_dy_rolling <- function(df,
                            window  = 36,
                            n_ahead = 10,
                            lag_max = 6) {

  cat("\n============================================================\n")
  cat(sprintf("DIEBOLD-YILMAZ ROLLING SPILLOVER (window = %d months)\n",
              window))
  cat("============================================================\n")

  ret_cols <- setdiff(names(df), "Month")
  ret_data <- df[, ret_cols]
  months   <- df$Month
  n        <- nrow(ret_data)

  if (n < window + lag_max) {
    warning("Too few observations for rolling window. Skipping.")
    return(NULL)
  }

  # Lag selection on full sample
  p <- as.integer(vars::VARselect(ret_data, lag.max = lag_max,
                             type = "const")$selection["AIC(n)"])

  tci_roll <- rep(NA_real_, n)
  net_roll  <- matrix(NA_real_, nrow = n, ncol = length(ret_cols),
                      dimnames = list(NULL, ret_cols))

  for (i in window:n) {
    idx <- (i - window + 1):i
    sub <- ret_data[idx, ]

    tryCatch({
      var_sub  <- vars::VAR(sub, p = p, type = "const")
      fevd_sub <- vars::fevd(var_sub, n.ahead = n_ahead)

      K     <- length(ret_cols)
      tbl   <- matrix(0, K, K)
      for (j in seq_len(K)) {
        tbl[j, ] <- colMeans(fevd_sub[[j]]) * 100
      }

      from_sp <- rowSums(tbl) - diag(tbl)
      to_sp   <- colSums(tbl) - diag(tbl)

      tci_roll[i]    <- sum(from_sp) / K
      net_roll[i, ]  <- to_sp - from_sp

    }, error = function(e) NULL)
  }

  roll_df <- data.frame(
    Month = months,
    TCI   = tci_roll
  ) %>% na.omit()

  # Plot TCI over time
  p_tci <- ggplot(roll_df, aes(Month, TCI)) +
    geom_line(colour = "steelblue", linewidth = 0.8) +
    geom_hline(yintercept = mean(roll_df$TCI, na.rm = TRUE),
               colour = "red", linetype = "dashed") +
    labs(title = sprintf("Rolling Total Connectedness Index (window = %d months)",
                         window),
         subtitle = "Dashed line = full-sample mean TCI",
         y = "TCI (%)", x = NULL) +
    theme_minimal()

  print(p_tci)

  # Plot net spillovers over time
  net_df <- as.data.frame(net_roll) %>%
    mutate(Month = months) %>%
    na.omit() %>%
    tidyr::pivot_longer(-Month, names_to = "Variable", values_to = "Net")

  p_net <- ggplot(net_df, aes(Month, Net, colour = Variable)) +
    geom_line(linewidth = 0.6) +
    geom_hline(yintercept = 0, colour = "black", linewidth = 0.4) +
    labs(title = "Rolling Net Spillovers",
         subtitle = "Positive = net transmitter, Negative = net receiver",
         y = "Net Spillover (%)", x = NULL, colour = NULL) +
    theme_minimal() +
    theme(legend.position = "top")

  print(p_net)

  list(
    tci_roll  = roll_df,
    net_roll  = net_roll,
    p_tci     = p_tci,
    p_net     = p_net
  )
}

# ============================================================
# 5. IMPULSE RESPONSE — commodity shock -> equity response
# ============================================================

run_irf <- function(dy_static,
                    impulse_var  = "commodity_ret",
                    response_var = NULL,
                    n_ahead      = 12) {

  # response_var defaults to the equity column (second column)
  if (is.null(response_var)) {
    all_vars     <- names(dy_static$var_model$varresult)
    response_var <- all_vars[grepl("_ret$", all_vars) &
                               !grepl("commodity|sp500|gsci|metals",
                                      all_vars)][1]
  }

  cat(sprintf("\nImpulse Response: %s -> %s\n",
              impulse_var, response_var))

  irf_obj <- vars::irf(dy_static$var_model,
                 impulse  = impulse_var,
                 response = response_var,
                 n.ahead  = n_ahead,
                 boot     = TRUE,
                 runs     = 500)

  plot(irf_obj,
       main = sprintf("IRF: %s shock -> %s response",
                      impulse_var, response_var))

  invisible(irf_obj)
}

# ============================================================
# 6. MASTER FUNCTION
# ============================================================

run_dy_pipeline <- function(commodity_df,
                             equity_df,
                             equity_label = "equity",
                             from         = as.Date("2016-01-01"),
                             n_ahead      = 10,
                             lag_max      = 6,
                             rolling_window = 36) {

  # Build dataset
  df <- build_dy_dataset(
    commodity_df  = commodity_df,
    equity_df     = equity_df,
    equity_label  = equity_label,
    from          = from
  )

  # Static DY spillover table
  dy_static <- run_dy_static(df,
                              n_ahead = n_ahead,
                              lag_max = lag_max)

  # Rolling DY
  dy_rolling <- run_dy_rolling(df,
                                window  = rolling_window,
                                n_ahead = n_ahead,
                                lag_max = lag_max)

  # IRF: commodity shock -> equity response
  run_irf(dy_static, impulse_var = "commodity_ret")

  list(
    data       = df,
    static     = dy_static,
    rolling    = dy_rolling
  )
}