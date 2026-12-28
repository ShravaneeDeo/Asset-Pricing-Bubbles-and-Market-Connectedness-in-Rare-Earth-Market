# ============================================================
# Bubble-Spillover Overlap Analysis
# ============================================================

library(ggplot2)
library(dplyr)
library(purrr)
library(lubridate)

source("R/00_Date_Config.R", encoding = "UTF-8")

as_date_safe <- function(x) {
  if (inherits(x, "Date")) return(x)
  as.Date(x)
}

validate_bubbles <- function(x) {
  if (is.null(x) || nrow(x) == 0) {
    return(data.frame(StartDate = as.Date(character()),
                      EndDate = as.Date(character())))
  }

  required <- c("StartDate", "EndDate")
  missing <- setdiff(required, names(x))
  if (length(missing)) {
    stop("Bubble data is missing: ", paste(missing, collapse = ", "))
  }

  x %>% mutate(
    StartDate = as_date_safe(StartDate),
    EndDate = as_date_safe(EndDate)
  ) %>%
    filter(!is.na(StartDate), !is.na(EndDate), StartDate <= EndDate)
}

combine_bubble_episodes <- function(equity_bubbles, china_bubbles,
                                    equity_label = "Equity") {
  eq <- validate_bubbles(equity_bubbles) %>%
    transmute(StartDate, EndDate, Source = equity_label)

  ch <- validate_bubbles(china_bubbles) %>%
    transmute(StartDate, EndDate, Source = "China Rare Earth Index")

  bind_rows(eq, ch)
}

plot_bubble_spillover_overlap <- function(rolling_df, bubble_episodes,
                                          equity_label = "Equity",
                                          save_path = NULL) {
  rolling_df <- rolling_df %>%
    mutate(Date = as_date_safe(Date)) %>%
    filter(is.finite(TCI), !is.na(Date))

  if (nrow(rolling_df) == 0) {
    warning("No valid rolling TCI observations available for plotting.")
    return(invisible(NULL))
  }

  bubbles <- validate_bubbles(bubble_episodes)
  x_min <- min(rolling_df$Date)
  x_max <- max(rolling_df$Date)

  bubbles <- bubbles %>%
    filter(EndDate >= x_min, StartDate <= x_max)

  fill_values <- c("steelblue", "firebrick")
  names(fill_values) <- c(equity_label, "China Rare Earth Index")

  p <- ggplot(rolling_df, aes(Date, TCI))

  if (nrow(bubbles) > 0) {
    p <- p + geom_rect(
      data = bubbles,
      aes(xmin = pmax(StartDate, x_min), xmax = pmin(EndDate, x_max),
          ymin = -Inf, ymax = Inf, fill = Source),
      alpha = 0.2,
      inherit.aes = FALSE
    )
  }

  p <- p +
    geom_line(color = "black", linewidth = 0.7) +
    scale_fill_manual(values = fill_values, name = "Bubble Episode") +
    coord_cartesian(xlim = c(x_min, x_max)) +
    labs(
      title = paste("Rolling Connectedness (TCI) and Bubble Episodes:", equity_label),
      x = NULL,
      y = "TCI (%)"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")

  print(p)
  if (!is.null(save_path)) {
    dir.create(dirname(save_path), recursive = TRUE, showWarnings = FALSE)
    ggsave(save_path, p, width = 10, height = 5.5, dpi = 300)
  }
  invisible(p)
}

# Fraction of calendar days in each TCI month covered by a bubble episode.
# This avoids assuming that weekly observations occur on Sundays or Fridays.
compute_bubble_intensity <- function(monthly_dates, bubble_episodes) {
  bubbles <- validate_bubbles(bubble_episodes)

  if (nrow(bubbles) == 0) {
    return(rep(0, length(monthly_dates)))
  }

  map_dbl(as_date_safe(monthly_dates), function(m_date) {
    month_start <- floor_date(m_date, "month")
    month_end <- ceiling_date(m_date, "month") - days(1)
    month_days <- seq(month_start, month_end, by = "day")

    covered <- vapply(month_days, function(day) {
      any(day >= bubbles$StartDate & day <= bubbles$EndDate)
    }, logical(1))

    mean(covered)
  })
}

compute_monthly_volatility <- function(monthly_dates, price_df,
                                       return_col = "log_return") {
  if (!all(c("Date", return_col) %in% names(price_df))) {
    stop("price_df must contain Date and ", return_col)
  }

  price_df <- price_df %>%
    mutate(Date = as_date_safe(Date)) %>%
    arrange(Date)

  map_dbl(as_date_safe(monthly_dates), function(m_date) {
    start <- floor_date(m_date, "month")
    end <- ceiling_date(m_date, "month") - days(1)
    values <- price_df[[return_col]][price_df$Date >= start & price_df$Date <= end]
    values <- values[is.finite(values)]
    if (length(values) < 2) NA_real_ else sd(values)
  })
}

summarize_bubble_spillover_intensity <- function(rolling_df, bubble_episodes,
                                                 price_df, equity_label = "Equity",
                                                 return_col = "log_return") {
  bubbles <- validate_bubbles(bubble_episodes)
  if (nrow(bubbles) == 0) {
    cat("\n[", equity_label, "] No bubble episodes detected.\n", sep = "")
    return(invisible(NULL))
  }

  analysis <- rolling_df %>%
    mutate(
      Date = as_date_safe(Date),
      bubble_intensity = compute_bubble_intensity(Date, bubbles),
      volatility = compute_monthly_volatility(Date, price_df, return_col)
    ) %>%
    filter(is.finite(TCI), is.finite(bubble_intensity), is.finite(volatility))

  if (nrow(analysis) < 5 || sd(analysis$bubble_intensity) == 0) {
    cat("\nInsufficient variation or observations for ", equity_label, ".\n", sep = "")
    return(invisible(list(data = analysis)))
  }

  pearson <- cor.test(analysis$TCI, analysis$bubble_intensity)
  spearman <- cor.test(analysis$TCI, analysis$bubble_intensity, method = "spearman")
  base_model <- lm(TCI ~ bubble_intensity, data = analysis)
  controlled_model <- lm(TCI ~ bubble_intensity + volatility, data = analysis)

  cat("\n=== Bubble Spillover Intensity: ", equity_label, " ===\n", sep = "")
  cat(sprintf("Pearson r = %.3f, p = %.4f\n", pearson$estimate, pearson$p.value))
  cat(sprintf("Spearman rho = %.3f, p = %.4f\n", spearman$estimate, spearman$p.value))
  print(summary(base_model))
  print(summary(controlled_model))

  invisible(list(data = analysis, cor_pearson = pearson,
                 cor_spearman = spearman, model_base = base_model,
                 model_controlled = controlled_model))
}

flag_high_tci <- function(rolling_df, method = "sd", threshold = 1,
                          percentile = 0.75) {
  if (method == "sd") {
    cutoff <- mean(rolling_df$TCI, na.rm = TRUE) +
      threshold * sd(rolling_df$TCI, na.rm = TRUE)
  } else if (method == "percentile") {
    cutoff <- quantile(rolling_df$TCI, percentile, na.rm = TRUE)
  } else {
    stop("method must be 'sd' or 'percentile'")
  }
  rolling_df %>% mutate(high_tci = is.finite(TCI) & TCI > cutoff)
}

summarize_high_tci_bubble_overlap <- function(rolling_df, bubble_episodes,
                                               equity_label = "Equity",
                                               method = "sd", threshold = 1,
                                               bubble_overlap_cutoff = 0) {
  bubbles <- validate_bubbles(bubble_episodes)
  if (nrow(bubbles) == 0) {
    cat("\n[", equity_label, "] No bubble episodes detected.\n", sep = "")
    return(invisible(NULL))
  }

  analysis <- rolling_df %>%
    mutate(Date = as_date_safe(Date)) %>%
    filter(is.finite(TCI)) %>%
    flag_high_tci(method, threshold) %>%
    mutate(
      bubble_intensity = compute_bubble_intensity(Date, bubbles),
      in_bubble = bubble_intensity > bubble_overlap_cutoff
    )

  tab <- table(High_TCI = analysis$high_tci, In_Bubble = analysis$in_bubble)
  fisher <- if (all(dim(tab) == c(2, 2))) fisher.test(tab) else NULL

  cat("\n=== High-TCI / Bubble Overlap: ", equity_label, " ===\n", sep = "")
  print(tab)
  if (!is.null(fisher)) print(fisher)

  invisible(list(data = analysis, table = tab, fisher = fisher))
}

run_bubble_spillover_overlap <- function(equity_result, china_result, dy_result,
                                         equity_label = "Equity", save_plots = FALSE,
                                         plot_dir = "R/Figures",
                                         return_col = "log_return") {
  if (is.null(dy_result$rolling$data)) {
    stop("dy_result$rolling$data is missing for ", equity_label)
  }

  visual_bubbles <- combine_bubble_episodes(
    equity_result$bubbles,
    china_result$radf$bubbles,
    equity_label
  )

  save_path <- if (save_plots) {
    file.path(plot_dir, paste0(gsub("[^A-Za-z0-9]+", "_", equity_label),
                               "_bubble_spillover_overlap.png"))
  } else NULL

  plot_bubble_spillover_overlap(
    dy_result$rolling$data, visual_bubbles, equity_label, save_path
  )

  intensity <- summarize_bubble_spillover_intensity(
    dy_result$rolling$data, equity_result$bubbles,
    equity_result$data, equity_label, return_col
  )

  high_tci <- summarize_high_tci_bubble_overlap(
    dy_result$rolling$data, equity_result$bubbles, equity_label
  )

  invisible(list(bubble_episodes_visual = visual_bubbles,
                 intensity = intensity, high_tci = high_tci))
}

run_china_bubble_spillover_test <- function(dy_result, china_result,
                                            equity_label = "Equity",
                                            return_col = "log_return") {
  summarize_bubble_spillover_intensity(
    dy_result$rolling$data,
    china_result$radf$bubbles,
    china_result$data,
    paste0(equity_label, " [China bubbles]"),
    return_col
  )
}

# ------------------------------------------------------------
# Analysis-only runner: run the asset pipelines first. This script does not
# source or rerun them, so upstream errors remain visible and results are reused.
# ------------------------------------------------------------

required_objects <- c(
  "ilu_result", "lyc_result", "mp_result", "remx_result", "china_result",
  "ilu_dy", "lyc_dy", "mp_dy", "remx_dy"
)

missing_objects <- required_objects[
  !vapply(required_objects, exists, logical(1), inherits = TRUE)
]

if (length(missing_objects) == 0) {
  dy_results <- list("ILU.AX" = ilu_dy, "LYC.AX" = lyc_dy,
                     "MP" = mp_dy, "REMX" = remx_dy)
  equity_results <- list("ILU.AX" = ilu_result, "LYC.AX" = lyc_result,
                         "MP" = mp_result, "REMX" = remx_result)

  overlap_results <- imap(dy_results, function(dy, asset) {
    run_bubble_spillover_overlap(
      equity_results[[asset]], china_result, dy,
      equity_label = asset, save_plots = TRUE
    )
  })

  china_test_results <- imap(dy_results, function(dy, asset) {
    run_china_bubble_spillover_test(dy, china_result, asset)
  })
} else {
  message("Overlap functions loaded. Run the asset pipelines first. Missing objects: ",
          paste(missing_objects, collapse = ", "))
}

