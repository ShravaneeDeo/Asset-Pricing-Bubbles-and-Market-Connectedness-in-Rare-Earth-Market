# ============================================================
# 08_Robustness1_Leave_One_Cluster_Out.R
# Leave-one-China-bubble-cluster-out robustness analysis
# ============================================================

library(dplyr)
library(purrr)
library(lubridate)
library(sandwich)
library(lmtest)
library(ggplot2)

aligned_path <- "dataset/processed/aligned_bubble_tci_all_systems.csv"
buffers <- c(0, 6)       # Months dropped on each side of a held-out cluster
nw_lag <- 6
min_bubble_months <- 3   # Skip systems with fewer China-bubble months

if (!file.exists(aligned_path)) {
  stop("Aligned data not found: ", aligned_path,
       ". Run R/Build_Aligned_Bubble_TCI.R first.")
}

# Find runs of consecutive months with positive China-bubble intensity.
add_clusters <- function(df, intensity_col = "china_intensity") {
  df <- df %>% arrange(Month)
  month_index <- year(df$Month) * 12 + month(df$Month)

  if (any(diff(month_index) != 1)) {
    stop("Monthly series has gaps; clusters cannot be defined from consecutive months.")
  }

  flag <- !is.na(df[[intensity_col]]) & df[[intensity_col]] > 0
  runs <- rle(flag)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1
  cluster_id <- rep(NA_integer_, nrow(df))
  k <- 0L

  for (i in seq_along(runs$values)) {
    if (runs$values[i]) {
      k <- k + 1L
      cluster_id[starts[i]:ends[i]] <- k
    }
  }

  df$cluster <- cluster_id
  df
}

cluster_labels <- function(df) {
  df %>%
    filter(!is.na(cluster)) %>%
    group_by(cluster) %>%
    summarise(
      first = min(Month),
      last = max(Month),
      months = n(),
      .groups = "drop"
    ) %>%
    mutate(label = paste0(
      "Drop cluster ", cluster, " (",
      format(first, "%b %Y"), " - ", format(last, "%b %Y"), ")"
    ))
}

# OLS slope with Newey-West standard errors.
fit_slope <- function(d, nw_lag) {
  if (nrow(d) < 10 || sd(d$china_intensity) == 0) return(NULL)

  model <- lm(TCI ~ china_intensity, data = d)
  lag_use <- min(nw_lag, nrow(d) - 2)
  vc <- sandwich::NeweyWest(
    model, lag = lag_use, prewhite = FALSE, adjust = TRUE
  )
  ct <- lmtest::coeftest(model, vcov. = vc)

  list(
    model = model,
    slope = ct["china_intensity", 1],
    se = ct["china_intensity", 2],
    p = ct["china_intensity", 4]
  )
}

# Drop each cluster (and optional buffer), refit, then predict the held-out
# cluster months. The benchmark predicts the training-sample intercept.
loco_system <- function(df, system_label, buffer = 0, nw_lag = 6) {
  df <- add_clusters(df)
  labs <- cluster_labels(df)
  month_index <- year(df$Month) * 12 + month(df$Month)

  make_row <- function(dropped, train, fit, held = NULL) {
    out <- data.frame(
      System = system_label,
      Dropped = dropped,
      Buffer = buffer,
      n = nrow(train),
      bubble_months = sum(train$china_intensity > 0),
      clusters_left = n_distinct(train$cluster[!is.na(train$cluster)]),
      slope = fit$slope,
      se_nw = fit$se,
      p_nw = fit$p,
      heldout_n = NA_integer_,
      heldout_mean_tci = NA_real_,
      pred_model = NA_real_,
      pred_bench = NA_real_,
      mse_model = NA_real_,
      mse_bench = NA_real_,
      stringsAsFactors = FALSE
    )

    if (!is.null(held) && nrow(held) > 0) {
      pred_model <- as.numeric(predict(fit$model, newdata = held))
      pred_bench <- unname(coef(fit$model)[["(Intercept)"]])
      out$heldout_n <- nrow(held)
      out$heldout_mean_tci <- mean(held$TCI)
      out$pred_model <- mean(pred_model)
      out$pred_bench <- pred_bench
      out$mse_model <- mean((held$TCI - pred_model)^2)
      out$mse_bench <- mean((held$TCI - pred_bench)^2)
    }
    out
  }

  full_fit <- fit_slope(df, nw_lag)
  if (is.null(full_fit)) return(NULL)
  rows <- list(make_row("None (full sample)", df, full_fit))

  for (k in seq_len(nrow(labs))) {
    cluster_idx <- which(df$cluster == labs$cluster[k])
    drop_lo <- min(month_index[cluster_idx]) - buffer
    drop_hi <- max(month_index[cluster_idx]) + buffer
    drop_idx <- month_index >= drop_lo & month_index <= drop_hi

    train <- df[!drop_idx, , drop = FALSE]
    held <- df[cluster_idx, , drop = FALSE]
    fit_k <- fit_slope(train, nw_lag)
    if (is.null(fit_k)) next

    rows[[length(rows) + 1L]] <- make_row(
      labs$label[k], train, fit_k, held
    )
  }

  bind_rows(rows)
}

aligned <- read.csv(aligned_path, stringsAsFactors = FALSE) %>%
  mutate(Month = as.Date(Month)) %>%
  filter(!is.na(Month), is.finite(TCI), is.finite(china_intensity))

needed_cols <- c("System", "Month", "TCI", "china_intensity")
missing_cols <- setdiff(needed_cols, names(aligned))
if (length(missing_cols)) {
  stop("Aligned CSV is missing required columns: ",
       paste(missing_cols, collapse = ", "))
}

systems <- unique(aligned$System)
results <- map_dfr(buffers, function(buffer) {
  map_dfr(systems, function(system_name) {
    d <- aligned %>%
      filter(System == system_name) %>%
      arrange(Month)
    n_bub <- sum(d$china_intensity > 0)

    if (n_bub < min_bubble_months) {
      message(sprintf(
        "[%s] only %d China-bubble month(s) in the TCI sample - skipped.",
        system_name, n_bub
      ))
      return(NULL)
    }
    loco_system(d, system_name, buffer = buffer, nw_lag = nw_lag)
  })
})

if (nrow(results) == 0) {
  stop("No systems met min_bubble_months; no robustness results were produced.")
}

results <- results %>%
  group_by(System, Buffer) %>%
  mutate(
    slope_vs_full = slope / slope[Dropped == "None (full sample)"],
    heldout_above_bench = heldout_mean_tci - pred_bench
  ) %>%
  ungroup()

cat("\n=== Leave-one-cluster-out: TCI ~ China bubble intensity ===\n")
cat("p_nw is descriptive: after dropping a cluster only two clusters remain.\n\n")
print(
  results %>%
    dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ round(.x, 3))) %>%
    dplyr::select(
      System, Buffer, Dropped, n, bubble_months, clusters_left,
      slope, se_nw, p_nw, slope_vs_full,
      heldout_n, heldout_mean_tci, pred_model, pred_bench,
      mse_model, mse_bench, heldout_above_bench
    ) %>%
    tibble::as_tibble(),
  n = Inf, width = Inf
)

dir.create("dataset/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("R/Figures/Comparison", recursive = TRUE, showWarnings = FALSE)
write.csv(results, "dataset/processed/loco_results.csv", row.names = FALSE)

plot_df <- results %>%
  mutate(Dropped = factor(Dropped, levels = rev(unique(Dropped))))

p <- ggplot(plot_df, aes(x = Dropped, y = slope)) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(ymin = slope - 1.96 * se_nw,
                      ymax = slope + 1.96 * se_nw)) +
  coord_flip() +
  facet_grid(System ~ Buffer, labeller = label_both) +
  labs(
    title = "Leave-one-cluster-out: slope of TCI on China-bubble intensity",
    subtitle = "Points and 95% Newey-West intervals (descriptive)",
    x = NULL,
    y = "Slope (TCI points per unit intensity)"
  ) +
  theme_minimal()

print(p)
ggsave(
  "R/Figures/Comparison/loco_slopes.png",
  plot = p, width = 11, height = 8, dpi = 300
)
