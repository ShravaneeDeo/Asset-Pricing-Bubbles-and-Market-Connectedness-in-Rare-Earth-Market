#Bubble-Spillover Overlap Analysis

library(ggplot2)
library(dplyr)
library(purrr)

combine_bubble_episodes <- function(equity_bubbles, china_bubbles, equity_label = "Equity") {

  eq <- equity_bubbles
  eq$Source <- equity_label   # safe even when nrow(eq) == 0

  ch <- china_bubbles
  ch$Source <- "China Rare Earth Index"   # safe even when nrow(ch) == 0

  combined <- dplyr::bind_rows(
    eq[, c("StartDate", "EndDate", "Source")],
    ch[, c("StartDate", "EndDate", "Source")]
  )

  combined$StartDate <- as.Date(combined$StartDate)
  combined$EndDate   <- as.Date(combined$EndDate)

  combined
}

plot_bubble_spillover_overlap <- function(rolling_df, bubble_episodes,
                                          equity_label = "Equity", save_path = NULL) {

  fill_values <- c("steelblue", "firebrick")
  names(fill_values) <- c(equity_label, "China Rare Earth Index")

  x_min <- min(rolling_df$Date, na.rm = TRUE)
  x_max <- max(rolling_df$Date, na.rm = TRUE)

  # Only keep bubble episodes that actually overlap the plotted TCI range
  bubble_episodes <- bubble_episodes[
    bubble_episodes$EndDate >= x_min & bubble_episodes$StartDate <= x_max,
  ]

  p <- ggplot() +
    { if (nrow(bubble_episodes) > 0)
        geom_rect(
          data = bubble_episodes,
          aes(xmin = pmax(StartDate, x_min), xmax = pmin(EndDate, x_max),
              ymin = -Inf, ymax = Inf, fill = Source),
          alpha = 0.2, inherit.aes = FALSE
        )
    } +
    geom_line(data = rolling_df, aes(x = Date, y = TCI), color = "black", linewidth = 0.7) +
    scale_fill_manual(values = fill_values, name = "Bubble Episode") +
    coord_cartesian(xlim = c(x_min, x_max)) +
    labs(
      title = sprintf("Rolling Connectedness (TCI) and Bubble Episodes: %s", equity_label),
      x = NULL, y = "TCI (%)"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")

  print(p)

  if (!is.null(save_path)) {
    ggsave(save_path, plot = p, width = 10, height = 5.5, dpi = 300)
  }

  invisible(p)
}

summarize_bubble_spillover_overlap <- function(rolling_df, bubble_episodes, equity_label = "Equity") {

  if (nrow(bubble_episodes) == 0) {
    cat(sprintf("\n[%s] No bubble episodes detected.\n", equity_label))
    return(invisible(NULL))
  }

  rolling_df <- rolling_df %>%
    mutate(
      in_bubble = purrr::map_lgl(Date, function(d) {
        any(d >= bubble_episodes$StartDate & d <= bubble_episodes$EndDate)
      })
    )

  summary_stats <- rolling_df %>%
    group_by(in_bubble) %>%
    summarise(n = n(), mean_TCI = mean(TCI, na.rm = TRUE), sd_TCI = sd(TCI, na.rm = TRUE), .groups = "drop")

  cat(sprintf("\n=== Bubble-Spillover Overlap Summary: %s ===\n", equity_label))
  print(summary_stats)

  in_vals  <- rolling_df$TCI[rolling_df$in_bubble]
  out_vals <- rolling_df$TCI[!rolling_df$in_bubble]

  if (length(in_vals) >= 2 && length(out_vals) >= 2) {
    t_result <- t.test(in_vals, out_vals)
    cat(sprintf("\nMean TCI inside bubble windows : %.2f%%\n", mean(in_vals)))
    cat(sprintf("Mean TCI outside bubble windows: %.2f%%\n", mean(out_vals)))
    cat(sprintf("Difference: %.2f pp (t = %.2f, p = %.4f)\n",
                mean(in_vals) - mean(out_vals), t_result$statistic, t_result$p.value))
  }

  invisible(list(summary = summary_stats, in_vals = in_vals, out_vals = out_vals))
}

run_bubble_spillover_overlap <- function(equity_result, china_result, dy_result,
                                         equity_label = "Equity",
                                         save_plots = FALSE, plot_dir = "R/figures") {

  bubble_episodes <- combine_bubble_episodes(
    equity_bubbles = equity_result$bubbles,
    china_bubbles  = china_result$radf$bubbles,
    equity_label   = equity_label
  )

  save_path <- NULL
  if (save_plots) {
    dir.create(plot_dir, recursive = TRUE, showWarnings = FALSE)
    label_clean <- gsub("\\.", "_", gsub("\\^", "", equity_label))
    save_path <- file.path(plot_dir, paste0(label_clean, "_bubble_spillover_overlap.png"))
  }

  plot_bubble_spillover_overlap(dy_result$rolling$data, bubble_episodes, equity_label, save_path)
  summary_result <- summarize_bubble_spillover_overlap(dy_result$rolling$data, bubble_episodes, equity_label)

  invisible(list(bubble_episodes = bubble_episodes, summary = summary_result))
}