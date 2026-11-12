# Bubble-Spillover Overlap Analysis 

library(ggplot2)
library(dplyr)
library(purrr)
library(lubridate)
library(sandwich)
library(lmtest)

# ------------------------------------------------------------
# 1. Combine equity + china bubble episodes (VISUAL ONLY)
# ------------------------------------------------------------

combine_bubble_episodes <- function(equity_bubbles, china_bubbles, equity_label = "Equity") {

  eq <- equity_bubbles
  eq$Source <- equity_label

  ch <- china_bubbles
  ch$Source <- "China Rare Earth Index"

  combined <- dplyr::bind_rows(
    eq[, c("StartDate", "EndDate", "Source")],
    ch[, c("StartDate", "EndDate", "Source")]
  )

  combined$StartDate <- as.Date(combined$StartDate)
  combined$EndDate <- as.Date(combined$EndDate)

  combined
}

# ------------------------------------------------------------
# 2. Visual overlay: rolling TCI + bubble episode bands
# ------------------------------------------------------------

plot_bubble_spillover_overlap <- function(rolling_df, bubble_episodes,
                                          equity_label = "Equity",
                                          save_path = NULL) {

  fill_values <- c("steelblue", "firebrick")
  names(fill_values) <- c(equity_label, "China Rare Earth Index")

  x_min <- min(rolling_df$Date, na.rm = TRUE)
  x_max <- max(rolling_df$Date, na.rm = TRUE)

  bubble_episodes <- bubble_episodes[
    bubble_episodes$EndDate >= x_min &
      bubble_episodes$StartDate <= x_max,
  ]

  p <- ggplot() +
    {
      if (nrow(bubble_episodes) > 0)
        geom_rect(
          data = bubble_episodes,
          aes(
            xmin = pmax(StartDate, x_min),
            xmax = pmin(EndDate, x_max),
            ymin = -Inf,
            ymax = Inf,
            fill = Source
          ),
          alpha = 0.2,
          inherit.aes = FALSE
        )
    } +
    geom_line(
      data = rolling_df,
      aes(x = Date, y = TCI),
      color = "black",
      linewidth = 0.7
    ) +
    scale_fill_manual(
      values = fill_values,
      name = "Bubble Episode"
    ) +
    coord_cartesian(xlim = c(x_min, x_max)) +
    labs(
      title = sprintf(
        "Rolling Connectedness (TCI) and Bubble Episodes: %s",
        equity_label
      ),
      x = NULL,
      y = "TCI (%)"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")

  print(p)

  if (!is.null(save_path)) {
    ggsave(
      save_path,
      plot = p,
      width = 10,
      height = 5.5,
      dpi = 300
    )
  }

  invisible(p)
}

# ------------------------------------------------------------
# 3. Monthly bubble intensity (share of weeks in a bubble)
#    Uses the series' actual weekly dates. Each week is assigned
#    to the calendar month of its date and flagged as in/out of a
#    bubble episode; a month's intensity is the share of its weeks
#    inside a bubble. The monthly TCI label (first day of the
#    month) is only used to identify the month.
# ------------------------------------------------------------

compute_bubble_intensity <- function(monthly_dates, bubble_episodes, weekly_dates) {

  monthly_dates <- as.Date(monthly_dates)
  weekly_dates  <- sort(unique(as.Date(weekly_dates)))

  if (nrow(bubble_episodes) == 0) {
    in_bubble_week <- rep(FALSE, length(weekly_dates))
  } else {
    in_bubble_week <- vapply(seq_along(weekly_dates), function(i) {
      w <- weekly_dates[i]
      any(w >= bubble_episodes$StartDate & w <= bubble_episodes$EndDate)
    }, logical(1))
  }

  week_month <- floor_date(weekly_dates, "month")

  purrr::map_dbl(monthly_dates, function(m_date) {
    idx <- week_month == floor_date(m_date, "month")
    if (!any(idx)) {
      return(NA_real_)
    }
    mean(in_bubble_week[idx])
  })
}

# Number of weekly observations falling in each calendar month
count_weeks_in_month <- function(monthly_dates, weekly_dates) {

  week_month <- floor_date(sort(unique(as.Date(weekly_dates))), "month")

  purrr::map_dbl(as.Date(monthly_dates), function(m_date) {
    sum(week_month == floor_date(m_date, "month"))
  })
}

# ------------------------------------------------------------
# 3a. Aligned monthly series per system
#     One row per TCI month: TCI, share of weeks in a bubble for
#     the equity's own bubbles and for China's bubbles, plus the
#     number of weeks behind each share.
#     (dplyr:: prefixes avoid masking by MASS::select etc.)
# ------------------------------------------------------------

build_aligned_series <- function(dy_result,
                                 equity_result,
                                 china_result,
                                 equity_label = "Equity") {

  tci <- dy_result$rolling$data %>%
    dplyr::transmute(
      Month = lubridate::floor_date(as.Date(Date), "month"),
      TCI = TCI
    ) %>%
    dplyr::arrange(Month)

  eq_bubbles <- equity_result$bubbles %>%
    dplyr::mutate(StartDate = as.Date(StartDate), EndDate = as.Date(EndDate))

  ch_bubbles <- china_result$radf$bubbles %>%
    dplyr::mutate(StartDate = as.Date(StartDate), EndDate = as.Date(EndDate))

  eq_weeks <- as.Date(equity_result$data$Date)
  ch_weeks <- as.Date(china_result$data$Date)

  tci %>%
    dplyr::mutate(
      System          = equity_label,
      own_intensity   = compute_bubble_intensity(Month, eq_bubbles, eq_weeks),
      china_intensity = compute_bubble_intensity(Month, ch_bubbles, ch_weeks),
      weeks_own       = count_weeks_in_month(Month, eq_weeks),
      weeks_china     = count_weeks_in_month(Month, ch_weeks)
    ) %>%
    dplyr::select(System, Month, TCI, own_intensity, china_intensity,
                  weeks_own, weeks_china)
}

# Two-panel plot: TCI on top, share of weeks in a bubble below
plot_aligned_series <- function(aligned, equity_label = "Equity", save_path = NULL) {

  panel_levels <- c("TCI (%)", "Share of weeks in bubble")
  own_label <- paste0(equity_label, " (own)")

  tci_df <- aligned %>%
    dplyr::transmute(Month, Panel = "TCI (%)", Value = TCI)

  int_df <- dplyr::bind_rows(
    aligned %>%
      dplyr::transmute(Month, Panel = "Share of weeks in bubble",
                       Series = own_label, Value = own_intensity),
    aligned %>%
      dplyr::transmute(Month, Panel = "Share of weeks in bubble",
                       Series = "China index", Value = china_intensity)
  )

  tci_df$Panel <- factor(tci_df$Panel, levels = panel_levels)
  int_df$Panel <- factor(int_df$Panel, levels = panel_levels)

  fill_values <- c("steelblue", "firebrick")
  names(fill_values) <- c(own_label, "China index")

  p <- ggplot() +
    geom_line(
      data = tci_df,
      aes(x = Month, y = Value),
      color = "black",
      linewidth = 0.7
    ) +
    geom_col(
      data = int_df,
      aes(x = Month, y = Value, fill = Series),
      position = position_dodge(width = 25),
      width = 25,
      na.rm = TRUE
    ) +
    facet_grid(Panel ~ ., scales = "free_y") +
    scale_fill_manual(values = fill_values, name = "Bubble source") +
    labs(
      title = sprintf("TCI and Monthly Bubble Intensity: %s", equity_label),
      x = NULL,
      y = NULL
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")

  print(p)

  if (!is.null(save_path)) {
    ggsave(save_path, plot = p, width = 10, height = 6, dpi = 300)
  }

  invisible(p)
}

# Prints how the TCI dates relate to the DY dataset months:
# number of rolling windows found vs expected for the configured
# window, and the window length implied by the number of TCI dates
check_tci_alignment <- function(dy_result, equity_label = "Equity", window = 48) {

  data_months <- as.Date(dy_result$data$Month)
  tci_dates   <- as.Date(dy_result$rolling$data$Date)

  n_data <- length(data_months)
  n_tci  <- length(tci_dates)

  implied_window <- n_data - n_tci + 1

  cat(sprintf(
    "\n[%s] DY data months: %s to %s (n = %d)\n",
    equity_label, format(min(data_months)), format(max(data_months)), n_data
  ))
  cat(sprintf(
    "[%s] TCI dates:      %s to %s (n = %d)\n",
    equity_label, format(min(tci_dates)), format(max(tci_dates)), n_tci
  ))
  cat(sprintf(
    "[%s] Windows expected for a %d-month window: %d | found: %d | implied window length: %d\n",
    equity_label, window, n_data - window + 1, n_tci, implied_window
  ))
  cat(sprintf(
    "[%s] Last TCI date equals last data month: %s (consistent with dating at window end)\n",
    equity_label, max(tci_dates) == max(data_months)
  ))

  invisible(implied_window)
}

# ------------------------------------------------------------
# 3b. Monthly realized volatility (for the confound check)
# ------------------------------------------------------------

compute_monthly_volatility <- function(monthly_dates, price_df, return_col = "log_return") {

  price_df <- price_df %>%
    mutate(Date = as.Date(Date)) %>%
    arrange(Date)

  purrr::map_dbl(monthly_dates, function(m_date) {

    month_start <- floor_date(m_date, "month")
    month_end   <- ceiling_date(m_date, "month") - 1

    rets <- price_df[[return_col]][
      price_df$Date >= month_start & price_df$Date <= month_end
    ]
    rets <- rets[!is.na(rets)]

    if (length(rets) < 2) {
      return(NA_real_)
    }

    sd(rets)
  })
}

# ------------------------------------------------------------
# 3c. Inference that respects temporal dependence
#     Rolling-window TCI observations overlap almost entirely, so
#     naive p-values (t-test, OLS, Pearson, Fisher) overstate
#     precision. Use Newey-West standard errors and a
#     circular-shift permutation test instead.
# ------------------------------------------------------------

hac_coef <- function(model, term, lag) {
  vc <- sandwich::NeweyWest(model, lag = lag, prewhite = FALSE, adjust = TRUE)
  ct <- lmtest::coeftest(model, vcov. = vc)
  c(est = ct[term, 1], se = ct[term, 2], p = ct[term, 4])
}

report_hac <- function(model, term, lags) {
  for (L in lags) {
    h <- hac_coef(model, term, L)
    cat(sprintf(
      "   Newey-West (lag %2d): slope = %.3f, SE = %.3f, p = %.4f\n",
      L, h["est"], h["se"], h["p"]
    ))
  }
}

# Shift x cyclically by k = 1..n-1 positions against y and compare the
# observed statistic with its distribution over shifts. This keeps the
# autocorrelation of both series intact. The smallest attainable p-value
# is 1/n (n = number of observations).
circular_shift_test <- function(x, y, stat_fun, two_sided = TRUE) {

  n <- length(x)
  obs <- stat_fun(x, y)

  null_stats <- vapply(seq_len(n - 1), function(k) {
    stat_fun(c(utils::tail(x, k), utils::head(x, n - k)), y)
  }, numeric(1))

  tol <- 1e-12

  extreme <- if (two_sided) {
    abs(null_stats) >= abs(obs) - tol
  } else {
    null_stats >= obs - tol
  }

  list(
    observed = obs,
    p = (1 + sum(extreme, na.rm = TRUE)) / (1 + sum(!is.na(null_stats))),
    n_shifts = n - 1
  )
}

# ------------------------------------------------------------
# 4. Bubble intensity vs TCI: correlation + OLS
#    Works for any bubble set (own equity bubbles or China bubbles)
#    when given the matching weekly dates.
# ------------------------------------------------------------

summarize_bubble_spillover_intensity <- function(rolling_df,
                                                  bubble_episodes,
                                                  weekly_dates,
                                                  price_df,
                                                  equity_label = "Equity",
                                                  return_col = "log_return",
                                                  nw_lags = c(6, 12, 24)) {

  bubble_episodes <- bubble_episodes %>%
    mutate(
      StartDate = as.Date(StartDate),
      EndDate = as.Date(EndDate)
    )

  if (nrow(bubble_episodes) == 0) {
    cat(sprintf("\n[%s] No bubble episodes detected — skipping.\n", equity_label))
    return(invisible(NULL))
  }

  analysis <- rolling_df %>%
    mutate(
      bubble_intensity = compute_bubble_intensity(Date, bubble_episodes, weekly_dates),
      volatility = compute_monthly_volatility(Date, price_df, return_col = return_col)
    ) %>%
    filter(!is.na(TCI), !is.na(bubble_intensity)) %>%
    arrange(Date)

  n_obs <- nrow(analysis)
  n_bubble_months <- sum(analysis$bubble_intensity > 0)

  cat(sprintf("\n=== Bubble Intensity vs TCI: %s ===\n", equity_label))
  cat(sprintf(
    "Observations: %d, months overlapping a bubble: %d\n",
    n_obs, n_bubble_months
  ))

  if (sd(analysis$bubble_intensity) == 0) {
    cat("No bubble intensity variation — skipping tests.\n")
    return(invisible(list(data = analysis)))
  }

  # Naive correlations (descriptive only: ignore temporal dependence)
  cor_p <- cor.test(analysis$TCI, analysis$bubble_intensity)
  cor_s <- cor.test(analysis$TCI, analysis$bubble_intensity,
                    method = "spearman", exact = FALSE)

  cat("\n-- Correlations (descriptive; naive p-values ignore dependence) --\n")
  cat(sprintf("Pearson  r = %.3f (naive p = %.4f)\n", cor_p$estimate, cor_p$p.value))
  cat(sprintf("Spearman rho = %.3f (naive p = %.4f)\n", cor_s$estimate, cor_s$p.value))

  perm <- circular_shift_test(
    analysis$bubble_intensity, analysis$TCI,
    stat_fun = function(x, y) cor(x, y),
    two_sided = TRUE
  )
  cat(sprintf(
    "Circular-shift permutation p (Pearson, %d shifts) = %.4f\n",
    perm$n_shifts, perm$p
  ))

  # Base model with HAC inference
  model_base <- lm(TCI ~ bubble_intensity, data = analysis)
  ms_base <- summary(model_base)

  cat("\n-- Base model: TCI ~ bubble_intensity --\n")
  cat(sprintf(
    "OLS slope = %.3f (naive SE = %.3f, naive p = %.4f), R^2 = %.3f\n",
    coef(model_base)[2], ms_base$coefficients[2, 2],
    ms_base$coefficients[2, 4], ms_base$r.squared
  ))
  report_hac(model_base, "bubble_intensity", nw_lags)

  # Volatility-controlled model with HAC inference
  analysis_v <- analysis %>% filter(!is.na(volatility))

  model_ctrl <- tryCatch(
    lm(TCI ~ bubble_intensity + volatility, data = analysis_v),
    error = function(e) NULL
  )

  if (!is.null(model_ctrl)) {
    cat("\n-- Controlled model: TCI ~ bubble_intensity + volatility --\n")
    cat("bubble_intensity:\n")
    report_hac(model_ctrl, "bubble_intensity", nw_lags)
    cat("volatility:\n")
    report_hac(model_ctrl, "volatility", nw_lags[1])
  } else {
    cat("\nControlled model could not be fit.\n")
  }

  invisible(list(
    data = analysis,
    cor_pearson = cor_p,
    cor_spearman = cor_s,
    permutation = perm,
    model_base = model_base,
    model_controlled = model_ctrl
  ))
}

# ------------------------------------------------------------
# 5. High-TCI vs bubble-month overlap
#    "In bubble" = calendar month overlaps a bubble (intensity > 0
#    by default). Fisher's p-value is shown as naive/descriptive;
#    the circular-shift p-value is the one to report.
# ------------------------------------------------------------

flag_high_tci <- function(rolling_df, method = "sd", threshold = 1, percentile = 0.75) {

  rolling_df %>%
    mutate(
      high_tci = if (method == "sd") {
        TCI > (mean(TCI, na.rm = TRUE) + threshold * sd(TCI, na.rm = TRUE))
      } else if (method == "percentile") {
        TCI > quantile(TCI, percentile, na.rm = TRUE)
      }
    )
}

summarize_high_tci_bubble_overlap <- function(rolling_df,
                                                bubble_episodes,
                                                weekly_dates,
                                                equity_label = "Equity",
                                                method = "sd",
                                                threshold = 1,
                                                bubble_overlap_cutoff = 0) {

  bubble_episodes <- bubble_episodes %>%
    mutate(StartDate = as.Date(StartDate), EndDate = as.Date(EndDate))

  if (nrow(bubble_episodes) == 0) {
    cat(sprintf("\n[%s] No bubble episodes detected — skipping.\n", equity_label))
    return(invisible(NULL))
  }

  analysis <- flag_high_tci(rolling_df, method = method, threshold = threshold) %>%
    mutate(
      bubble_intensity = compute_bubble_intensity(Date, bubble_episodes, weekly_dates),
      in_bubble = bubble_intensity > bubble_overlap_cutoff
    ) %>%
    filter(!is.na(TCI), !is.na(bubble_intensity)) %>%
    arrange(Date)

  tab <- table(
    High_TCI  = factor(analysis$high_tci, levels = c(FALSE, TRUE)),
    In_Bubble = factor(analysis$in_bubble, levels = c(FALSE, TRUE))
  )

  n <- nrow(analysis)
  n_high <- sum(analysis$high_tci)
  n_bub <- sum(analysis$in_bubble)
  observed <- tab["TRUE", "TRUE"]
  expected <- n_high * n_bub / n

  cat(sprintf("\n=== High-TCI / Bubble-Month Overlap: %s ===\n", equity_label))
  print(tab)

  cat(sprintf(
    "\nMonths: %d | high-TCI: %d | overlapping a bubble: %d\n",
    n, n_high, n_bub
  ))
  cat(sprintf(
    "High-TCI months in a bubble month: observed %d, expected by chance %.2f\n",
    observed, expected
  ))

  ft <- tryCatch(fisher.test(tab), error = function(e) NULL)
  if (!is.null(ft)) {
    cat(sprintf(
      "Fisher's exact (naive; ignores dependence): p = %.4f, OR = %.2f\n",
      ft$p.value, ft$estimate
    ))
  }

  perm <- circular_shift_test(
    analysis$in_bubble, analysis$high_tci,
    stat_fun = function(x, y) sum(x & y),
    two_sided = FALSE
  )
  cat(sprintf(
    "Circular-shift permutation p (overlap count, one-sided, %d shifts) = %.4f\n",
    perm$n_shifts, perm$p
  ))

  invisible(list(
    data = analysis, table = tab, fisher = ft, permutation = perm,
    observed = observed, expected = expected
  ))
}

# ------------------------------------------------------------
# 6. Per-asset runner: visual overlay + tests on the asset's
#    OWN bubbles (China excluded)
# ------------------------------------------------------------

run_bubble_spillover_overlap <- function(equity_result,
                                         china_result,
                                         dy_result,
                                         equity_label = "Equity",
                                         save_plots = FALSE,
                                         plot_dir = "R/figures",
                                         return_col = "log_return",
                                         nw_lags = c(6, 12, 24)) {

  bubble_episodes_visual <- combine_bubble_episodes(
    equity_bubbles = equity_result$bubbles,
    china_bubbles = china_result$radf$bubbles,
    equity_label = equity_label
  )

  save_path <- NULL

  if (save_plots) {

    dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)

    label_clean <- gsub("\\.", "_", gsub("\\^", "", equity_label))

    save_path <- file.path(
      plot_dir,
      paste0(label_clean, "_bubble_spillover_overlap.png")
    )
  }

  plot_bubble_spillover_overlap(
    dy_result$rolling$data,
    bubble_episodes_visual,
    equity_label,
    save_path
  )

  weekly_dates <- equity_result$data$Date

  intensity_result <- summarize_bubble_spillover_intensity(
    rolling_df = dy_result$rolling$data,
    bubble_episodes = equity_result$bubbles,
    weekly_dates = weekly_dates,
    price_df = equity_result$data,
    equity_label = paste0(equity_label, " [own bubbles]"),
    return_col = return_col,
    nw_lags = nw_lags
  )

  high_tci_result <- summarize_high_tci_bubble_overlap(
    rolling_df = dy_result$rolling$data,
    bubble_episodes = equity_result$bubbles,
    weekly_dates = weekly_dates,
    equity_label = paste0(equity_label, " [own bubbles]")
  )

  invisible(
    list(
      bubble_episodes_visual = bubble_episodes_visual,
      intensity = intensity_result,
      high_tci = high_tci_result
    )
  )
}

# ------------------------------------------------------------
# 7. China-bubble test per asset system
#    China's own bubbles vs each system's TCI, using China's
#    weekly dates and returns.
# ------------------------------------------------------------

run_china_bubble_spillover_test <- function(dy_result,
                                             china_result,
                                             equity_label = "Equity",
                                             return_col = "log_return",
                                             nw_lags = c(6, 12, 24)) {

  cat(sprintf("\n\n########## CHINA BUBBLE TEST (system: %s) ##########\n", equity_label))

  china_weekly_dates <- china_result$data$Date

  intensity_result <- summarize_bubble_spillover_intensity(
    rolling_df = dy_result$rolling$data,
    bubble_episodes = china_result$radf$bubbles,
    weekly_dates = china_weekly_dates,
    price_df = china_result$data,
    equity_label = paste0(equity_label, " [China bubbles]"),
    return_col = return_col,
    nw_lags = nw_lags
  )

  high_tci_result <- summarize_high_tci_bubble_overlap(
    rolling_df = dy_result$rolling$data,
    bubble_episodes = china_result$radf$bubbles,
    weekly_dates = china_weekly_dates,
    equity_label = paste0(equity_label, " [China bubbles]")
  )

  invisible(list(intensity = intensity_result, high_tci = high_tci_result))
}

# ------------------------------------------------------------
# 8. Combined multi-asset overlay plot (facet by asset)
# ------------------------------------------------------------

plot_combined_bubble_spillover <- function(dy_results,
                                           equity_bubbles_list,
                                           china_bubbles,
                                           save_path = NULL) {

  rolling_all <- purrr::imap_dfr(
    dy_results,
    function(dy, asset) {
      if (is.null(dy$rolling)) return(NULL)
      dy$rolling$data %>% mutate(Asset = asset)
    }
  )

  china_bands <- purrr::map_dfr(
    names(dy_results),
    function(asset) {
      if (nrow(china_bubbles) == 0) return(NULL)
      china_bubbles %>%
        transmute(
          StartDate = as.Date(StartDate),
          EndDate = as.Date(EndDate),
          Source = "China Rare Earth Index",
          Asset = asset
        )
    }
  )

  equity_bands <- purrr::imap_dfr(
    equity_bubbles_list,
    function(bubbles, asset) {
      if (nrow(bubbles) == 0) return(NULL)
      bubbles %>%
        transmute(
          StartDate = as.Date(StartDate),
          EndDate = as.Date(EndDate),
          Source = asset,
          Asset = asset
        )
    }
  )

  bands_all <- dplyr::bind_rows(china_bands, equity_bands)

  fill_values <- c("China Rare Earth Index" = "firebrick")
  for (asset in names(dy_results)) {
    fill_values[asset] <- "steelblue"
  }

  p <- ggplot() +
    {
      if (nrow(bands_all) > 0)
        geom_rect(
          data = bands_all,
          aes(xmin = StartDate, xmax = EndDate, ymin = -Inf, ymax = Inf, fill = Source),
          alpha = 0.2,
          inherit.aes = FALSE
        )
    } +
    geom_line(
      data = rolling_all,
      aes(x = Date, y = TCI),
      color = "black",
      linewidth = 0.6
    ) +
    scale_fill_manual(values = fill_values, name = "Bubble Episode") +
    facet_wrap(~Asset, ncol = 2, scales = "free_y") +
    labs(
      title = "Rolling Connectedness (TCI) and Bubble Episodes by Asset",
      x = NULL,
      y = "TCI (%)"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")

  print(p)

  if (!is.null(save_path)) {
    ggsave(save_path, plot = p, width = 12, height = 8, dpi = 300)
  }

  invisible(p)
}

# ------------------------------------------------------------
# 9. Run pipeline per asset, then tests, aligned series, plots
# ------------------------------------------------------------
invisible(capture.output(
  suppressMessages(
    suppressWarnings(
      source("R/ILU_R.r", encoding = "UTF-8", echo = FALSE)
    )
  )
))

invisible(capture.output(
  suppressMessages(
    suppressWarnings(
      source("R/LYC_R.r", encoding = "UTF-8", echo = FALSE)
    )
  )
))

invisible(capture.output(
  suppressMessages(
    suppressWarnings(
      source("R/MP_R.r", encoding = "UTF-8", echo = FALSE)
    )
  )
))

invisible(capture.output(
  suppressMessages(
    suppressWarnings(
      source("R/REMX_R.r", encoding = "UTF-8", echo = FALSE)
    )
  )
))


dy_results <- list(
  "ILU.AX" = ilu_dy,
  "LYC.AX" = lyc_dy,
  "MP" = mp_dy,
  "REMX" = remx_dy
)

equity_bubbles_list <- list(
  "ILU.AX" = ilu_result$bubbles,
  "LYC.AX" = lyc_result$bubbles,
  "MP" = mp_result$bubbles,
  "REMX" = remx_result$bubbles
)

equity_results_list <- list(
  "ILU.AX" = ilu_result,
  "LYC.AX" = lyc_result,
  "MP" = mp_result,
  "REMX" = remx_result
)

# --- Alignment check: how TCI dates relate to the data months ---
purrr::iwalk(
  dy_results,
  function(dy, asset) check_tci_alignment(dy, asset, window = 48)
)

# --- Aligned monthly series per system (TCI + share of weeks in bubble) ---
aligned_results <- purrr::imap(
  dy_results,
  function(dy, asset) {
    build_aligned_series(
      dy_result = dy,
      equity_result = equity_results_list[[asset]],
      china_result = china_result,
      equity_label = asset
    )
  }
)

aligned_all <- dplyr::bind_rows(aligned_results)

dir.create("dataset/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("R/Figures/Comparison", recursive = TRUE, showWarnings = FALSE)

write.csv(
  aligned_all,
  "dataset/processed/aligned_bubble_tci_all_systems.csv",
  row.names = FALSE
)

purrr::iwalk(
  aligned_results,
  function(df, asset) {
    label_clean <- gsub("\\.", "_", gsub("\\^", "", asset))

    plot_aligned_series(
      df,
      equity_label = asset,
      save_path = file.path(
        "R/Figures/Comparison",
        paste0(label_clean, "_aligned_bubble_tci.png")
      )
    )
  }
)

cat("\n=== Aligned series summary (months, months with any bubble week) ===\n")
print(
  aligned_all %>%
    dplyr::group_by(System) %>%
    dplyr::summarise(
      months = dplyr::n(),
      first_month = min(Month),
      last_month = max(Month),
      months_own_bubble = sum(own_intensity > 0, na.rm = TRUE),
      months_china_bubble = sum(china_intensity > 0, na.rm = TRUE),
      .groups = "drop"
    )
)

# --- Own-bubble tests + overlay plot per asset ---
overlap_results <- purrr::imap(
  dy_results,
  function(dy, asset) {
    run_bubble_spillover_overlap(
      equity_result = equity_results_list[[asset]],
      china_result = china_result,
      dy_result = dy,
      equity_label = asset,
      save_plots = TRUE
    )
  }
)

# --- China-bubble tests for every system ---
china_test_results <- purrr::imap(
  dy_results,
  function(dy, asset) {
    run_china_bubble_spillover_test(
      dy_result = dy,
      china_result = china_result,
      equity_label = asset
    )
  }
)

# --- Combined faceted overlay across all four assets (visual only) ---
plot_combined_bubble_spillover(
  dy_results = dy_results,
  equity_bubbles_list = equity_bubbles_list,
  china_bubbles = china_result$radf$bubbles,
  save_path = "R/Figures/Comparison/combined_bubble_spillover.png"
)