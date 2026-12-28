# ============================================================
# 09_Wild_Bootstrap_GSADF.R
# Wild-bootstrap robustness check of the GSADF test and of the
# BSADF date-stamping, for all equities, the ETF, the benchmark
# indices and the China Rare Earth Price Index.
# Uses existing pipeline result objects by default. Set source_pipelines
# below to TRUE only when you want to rerun the asset pipelines first.
# ============================================================

library(exuber)
library(dplyr)
library(purrr)
library(ggplot2)

source("R/01_Detect_Bubbles.R", encoding = "UTF-8")
source("R/00_Date_Config.R", encoding = "UTF-8")

# ------------------------------------------------------------
# Settings
# ------------------------------------------------------------

nboot            <- 1000                       # use 2000 or more for the final run
weight_types     <- c("normal", "rademacher")  # use "normal" alone for a quicker run
boot_seed        <- 42
n_cores          <- 1                          # > 1 uses a PSOCK cluster (works on Windows)
window           <- 5
persistence      <- 0.8
min_duration     <- 2
run_labels       <- NULL                       # NULL = all series found, or e.g. c("LYC.AX", "China REPI")
source_pipelines <- FALSE                      # TRUE runs the six equity/index scripts first
source_missing_benchmarks <- TRUE              # load only S&P benchmark bubble scripts if needed

display_names <- c("^GSPC" = "S&P 500", "^SPGSCI" = "S&P GSCI")
order_pref    <- c("ILU.AX", "LYC.AX", "MP", "REMX", "S&P 500", "S&P GSCI", "China REPI")

# ------------------------------------------------------------
# 0. Optionally (re)run the pipeline scripts so that every
#    result object comes from the same data download
# ------------------------------------------------------------

if (source_pipelines) {

  pipeline_files <- c(
    "R/ILU_R.R", "R/LYC_R.R", "R/MP_R.R", "R/REMX_R.R",
    "R/S&P500_R.R", "R/S&PGSCI_R.R"
  )

  for (f in pipeline_files) {
    message("Sourcing ", f)
    invisible(capture.output(
      suppressMessages(
        suppressWarnings(
          source(f, encoding = "UTF-8", echo = FALSE)
        )
      )
    ))
  }
}

# ------------------------------------------------------------
# 1. Wild bootstrap of the RADF statistics under the unit-root null
#    y*_t = y*_{t-1} + w_t * dy_t, with random weights w_t
# ------------------------------------------------------------

wild_bootstrap_radf <- function(y,
                                nboot = 1000,
                                weights = c("normal", "rademacher"),
                                seed = 42,
                                n_cores = 1) {

  weights <- match.arg(weights)
  y  <- as.numeric(y)
  n  <- length(y)
  dy <- diff(y)

  # local helpers so that they are also available on cluster workers
  g_of <- function(r) as.numeric(r[["gsadf"]])[1]

  b_of <- function(r) {
    x <- r[["bsadf"]]
    x <- if (is.matrix(x) || is.data.frame(x)) as.numeric(x[, 1]) else as.numeric(x)
    x[!is.na(x)]
  }

  one_boot <- function(i) {
    w <- if (weights == "normal") {
      stats::rnorm(n - 1)
    } else {
      sample(c(-1, 1), n - 1, replace = TRUE)
    }

    y_star <- y[1] + c(0, cumsum(w * dy))
    r <- exuber::radf(y_star)

    list(gsadf = g_of(r), bsadf = b_of(r))
  }

  t0 <- Sys.time()
  invisible(one_boot(0))
  t_one <- as.numeric(difftime(Sys.time(), t0, units = "secs"))

  message(sprintf(
    "  one replication: %.2f s; expected total about %.1f min (%d replications, %d core(s))",
    t_one, t_one * nboot / n_cores / 60, nboot, n_cores
  ))

  if (n_cores > 1) {

    cl <- parallel::makeCluster(n_cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterSetRNGStream(cl, seed)
    res <- parallel::parLapply(cl, seq_len(nboot), one_boot)

  } else {

    set.seed(seed)
    res <- vector("list", nboot)

    for (b in seq_len(nboot)) {
      res[[b]] <- one_boot(b)
      if (b %% 250 == 0) message(sprintf("  %d / %d replications", b, nboot))
    }
  }

  g    <- vapply(res, function(z) z$gsadf, numeric(1))
  lens <- vapply(res, function(z) length(z$bsadf), integer(1))

  if (length(unique(lens)) != 1) {
    stop("Bootstrap BSADF sequences have different lengths.")
  }

  B <- do.call(rbind, lapply(res, function(z) z$bsadf))

  probs <- c(0.90, 0.95, 0.99)

  gsadf_cv <- stats::quantile(g, probs = probs, names = FALSE)
  names(gsadf_cv) <- c("90%", "95%", "99%")

  bsadf_cv <- t(apply(B, 2, stats::quantile, probs = probs, names = FALSE))
  colnames(bsadf_cv) <- c("90%", "95%", "99%")

  list(
    gsadf_boot = g,
    gsadf_cv   = gsadf_cv,
    bsadf_cv   = bsadf_cv,
    nboot      = nboot
  )
}

# ------------------------------------------------------------
# 2. Helpers for comparing episodes
# ------------------------------------------------------------

same_episodes <- function(a, b) {

  if (is.null(a) || is.null(b)) return(NA)
  if (nrow(a) != nrow(b)) return(FALSE)
  if (nrow(a) == 0) return(TRUE)

  isTRUE(all(as.Date(a$StartDate) == as.Date(b$StartDate))) &&
    isTRUE(all(as.Date(a$EndDate) == as.Date(b$EndDate)))
}

episodes_long <- function(label, weights, mc, wb) {

  mk <- function(x, method) {
    if (is.null(x) || nrow(x) == 0) return(NULL)
    data.frame(
      Series   = label,
      Weights  = weights,
      Method   = method,
      Start    = as.Date(x$StartDate),
      End      = as.Date(x$EndDate),
      Peak     = as.Date(x$PeakDate),
      Weeks    = x$Duration,
      MaxBSADF = x$MaxBSADF,
      stringsAsFactors = FALSE
    )
  }

  dplyr::bind_rows(mk(mc, "Monte Carlo"), mk(wb, "Wild bootstrap"))
}

# ------------------------------------------------------------
# 3. Check for one series and one weight type
# ------------------------------------------------------------

run_wb_check <- function(s, weight_type) {

  label <- s$label
  cat(sprintf("\n=== %s | weights: %s ===\n", label, weight_type))

  y     <- as.numeric(stats::na.omit(s$df$log_price))
  r_obs <- exuber::radf(y)
  g_obs <- get_gsadf_stat(r_obs)
  g_sto <- suppressWarnings(as.numeric(s$stored)[1])

  if (is.na(g_sto)) {
    warning(sprintf("[%s] no stored GSADF to compare with; specification check skipped.", label))
  } else if (abs(g_obs - g_sto) > 1e-6) {
    stop(sprintf(
      "recomputed GSADF (%.6f) differs from the stored value (%.6f): the radf() specification or the data vintage differs from the pipeline's. Re-run that pipeline script.",
      g_obs, g_sto
    ))
  }

  wb <- wild_bootstrap_radf(
    y,
    nboot   = nboot,
    weights = weight_type,
    seed    = boot_seed,
    n_cores = n_cores
  )

  mc_cv95 <- tryCatch(get_gsadf_cv95(s$cv), error = function(e) NA_real_)
  wb_cv95 <- unname(wb$gsadf_cv["95%"])
  p_wb    <- (1 + sum(wb$gsadf_boot >= g_obs)) / (length(wb$gsadf_boot) + 1)

  det_args <- list(
    price_df     = s$df,
    radf_obj     = r_obs,
    price_col    = s$price_col,
    date_col     = "Date",
    window       = window,
    persistence  = persistence,
    min_duration = min_duration
  )

  dated_mc <- tryCatch(
    do.call(detect_bubbles, c(det_args, list(cv = s$cv))),
    error = function(e) NULL
  )

  dated_wb <- do.call(
    detect_bubbles,
    c(det_args, list(cv = list(gsadf_cv = wb$gsadf_cv, bsadf_cv = wb$bsadf_cv)))
  )

  mc_bub <- if (is.null(dated_mc)) NULL else dated_mc$bubbles
  wb_bub <- dated_wb$bubbles

  row <- data.frame(
    Series           = label,
    Weights          = weight_type,
    N                = length(y),
    Last_week        = as.character(max(as.Date(s$df$Date))),
    GSADF            = g_obs,
    MC_cv95          = mc_cv95,
    WB_cv95          = wb_cv95,
    WB_p             = p_wb,
    Reject_MC        = g_obs > mc_cv95,
    Reject_WB        = g_obs > wb_cv95,
    Bubbles_stored   = s$stored_bubbles,
    Bubbles_MC       = if (is.null(mc_bub)) NA_integer_ else nrow(mc_bub),
    Bubbles_WB       = nrow(wb_bub),
    Candidates_WB    = nrow(dated_wb$bubbles_ungated),
    Episodes_same    = same_episodes(mc_bub, wb_bub),
    nboot            = nboot,
    stringsAsFactors = FALSE
  )

  if (!is.na(row$Bubbles_MC) && row$Bubbles_MC != row$Bubbles_stored) {
    warning(sprintf(
      "[%s] re-run with the stored critical values gives %d bubble(s), the pipeline stored %d.",
      label, row$Bubbles_MC, row$Bubbles_stored
    ))
  }

  cat(sprintf(
    "GSADF = %.3f | MC 95%% cv = %.3f | WB 95%% cv = %.3f | bootstrap p = %.4f | reject MC: %s, reject WB: %s\n",
    g_obs, mc_cv95, wb_cv95, p_wb,
    format(row$Reject_MC), format(row$Reject_WB)
  ))

  if (!isTRUE(row$Episodes_same)) {
    cat("Episodes differ between the two critical-value sets.\n")
    cat("Monte Carlo bubbles:\n")
    print(as.data.frame(mc_bub))
    cat("Wild-bootstrap bubbles:\n")
    print(as.data.frame(wb_bub))
  }

  plot_df <- dated_wb$series %>%
    dplyr::transmute(Date, BSADF, WB_cv95 = CV95)

  if (!is.null(dated_mc)) {
    plot_df$MC_cv95 <- dated_mc$series$CV95
  }

  p <- ggplot(plot_df, aes(x = Date)) +
    geom_line(aes(y = BSADF, colour = "BSADF"), linewidth = 0.6) +
    geom_line(aes(y = WB_cv95, colour = "Wild bootstrap 95% cv"),
              linetype = "dashed") +
    {
      if ("MC_cv95" %in% names(plot_df))
        geom_line(aes(y = MC_cv95, colour = "Monte Carlo 95% cv"),
                  linetype = "dotted")
    } +
    scale_colour_manual(
      values = c(
        "BSADF" = "black",
        "Wild bootstrap 95% cv" = "firebrick",
        "Monte Carlo 95% cv" = "steelblue"
      ),
      name = NULL
    ) +
    labs(
      title = sprintf("BSADF and 95%% critical values: %s (%s weights)", label, weight_type),
      x = NULL, y = "BSADF statistic"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")

  print(p)

  dir.create("R/Figures/Comparison", recursive = TRUE, showWarnings = FALSE)
  label_clean <- gsub("[^A-Za-z0-9]+", "_", label)

  ggsave(
    file.path("R/Figures/Comparison",
              paste0("wb_bsadf_", label_clean, "_", weight_type, ".png")),
    plot = p, width = 10, height = 5, dpi = 300
  )

  invisible(list(
    row      = row,
    episodes = episodes_long(label, weight_type, mc_bub, wb_bub),
    wb       = wb
  ))
}

# ------------------------------------------------------------
# 4. Find the series in the session
#    Equity, ETF and S&P results store critical values inside radf$cv
#    (some variants also expose them at the top level as cv).
# ------------------------------------------------------------

discover_pipeline_results <- function(env = globalenv()) {

  out <- list()

  for (nm in ls(env)) {

    x <- get(nm, envir = env)

    is_result <- nm != "china_result" && is.list(x) &&
      all(c("data", "radf", "bubbles") %in% names(x)) &&
      is.data.frame(x$data) &&
      "log_price" %in% names(x$data) &&
      is.list(x$radf) && !is.null(x$radf$cv)

    if (!is_result) next

    tk    <- attr(x$data, "ticker")
    raw   <- if (is.null(tk)) nm else tk
    label <- if (raw %in% names(display_names)) display_names[[raw]] else raw

    out[[label]] <- list(
      label          = label,
      df             = x$data,
      price_col      = "Close",
      stored         = x$radf$gsadf,
      cv             = x$radf$cv,
      stored_bubbles = nrow(x$bubbles)
    )
  }

  out
}

# Load only missing benchmark bubble results. This does not rerun the equity
# connectedness pipelines, which are not needed for the benchmark GSADF tests.
source_first_existing <- function(paths) {
  path <- paths[file.exists(paths)][1]
  if (is.na(path)) return(FALSE)
  message("Loading missing benchmark result from ", path)
  source(path, encoding = "UTF-8", echo = FALSE, local = .GlobalEnv)
  TRUE
}

if (source_missing_benchmarks) {
  found <- discover_pipeline_results()

  if (!"S&P 500" %in% names(found)) {
    if (!source_first_existing(c("R/SP500_R.R", "R/S&P500_R.r"))) {
      message("S&P 500 result is missing and no S&P 500 runner was found.")
    }
  }

  found <- discover_pipeline_results()
  if (!"S&P GSCI" %in% names(found)) {
    if (!source_first_existing(c("R/SPGSCI_R.R", "R/S&PGSCI_R.r"))) {
      message("S&P GSCI result is missing and no S&P GSCI runner was found.")
    }
  }
}

series_list <- discover_pipeline_results()

if (exists("china_result", envir = globalenv())) {

  cr <- get("china_result", envir = globalenv())

  series_list[["China REPI"]] <- list(
    label          = "China REPI",
    df             = cr$data,
    price_col      = "price",
    stored         = cr$radf$gsadf,
    cv             = cr$radf$cv,
    stored_bubbles = nrow(cr$radf$bubbles)
  )
}

series_list <- series_list[order(match(names(series_list), order_pref))]

if (length(series_list) == 0) {
  stop("No pipeline results found. Run the asset scripts first or set source_pipelines <- TRUE.")
}

missing_series <- setdiff(order_pref, names(series_list))
if (length(missing_series) > 0) {
  message("Not found in the session: ", paste(missing_series, collapse = ", "),
          " (set source_pipelines <- TRUE or run their scripts first).")
}

cat("\nSeries found (check that the data vintage is the same):\n")
print(
  data.frame(
    Series    = names(series_list),
    N         = vapply(series_list, function(s) sum(!is.na(s$df$log_price)), integer(1)),
    Last_week = vapply(series_list, function(s) as.character(max(as.Date(s$df$Date))), character(1)),
    row.names = NULL
  )
)

selected <- if (is.null(run_labels)) {
  series_list
} else {
  series_list[names(series_list) %in% run_labels]
}

# ------------------------------------------------------------
# 5. Run everything
# ------------------------------------------------------------

res_all <- list()

for (wt in weight_types) {

  cat(sprintf("\n########## Weights: %s ##########\n", wt))

  for (s in selected) {

    out <- tryCatch(
      run_wb_check(s, wt),
      error = function(e) {
        message(sprintf("[%s | %s] FAILED: %s", s$label, wt, conditionMessage(e)))
        NULL
      }
    )

    if (!is.null(out)) {
      res_all[[paste(wt, s$label, sep = " | ")]] <- out
    }
  }
}

if (length(res_all) == 0) {
  stop("No series completed.")
}

wb_table       <- dplyr::bind_rows(lapply(res_all, function(z) z$row))
episodes_table <- dplyr::bind_rows(lapply(res_all, function(z) z$episodes))

# ------------------------------------------------------------
# 6. Summary tables and files
# ------------------------------------------------------------

cat("\n=== Wild-bootstrap robustness of the GSADF test ===\n")
print(
  as.data.frame(
    wb_table %>%
      dplyr::select(Series, Weights, N, GSADF, MC_cv95, WB_cv95, WB_p,
                    Reject_MC, Reject_WB, Bubbles_MC, Bubbles_WB,
                    Candidates_WB, Episodes_same)
  ),
  row.names = FALSE, digits = 4
)

flips <- wb_table %>%
  dplyr::filter(Reject_MC %in% TRUE, Reject_WB %in% FALSE)

if (nrow(flips) > 0) {
  cat("\nReject under Monte Carlo but not under the wild bootstrap:\n")
  print(unique(flips$Series))
}

cat("\n=== Bubble episodes under both critical-value sets ===\n")
print(as.data.frame(episodes_table), row.names = FALSE)

dir.create("dataset/processed", recursive = TRUE, showWarnings = FALSE)
write.csv(wb_table, "dataset/processed/wild_bootstrap_gsadf.csv", row.names = FALSE)
write.csv(episodes_table, "dataset/processed/wild_bootstrap_episodes.csv", row.names = FALSE)
