# 01. Detect bubbles in price series using the GSADF test and its BSADF components.

library(exuber)

extract_cv95 <- function(x) {
  if (is.null(x)) {
    return(numeric(0))
  }

  if (is.matrix(x) || is.data.frame(x)) {
    if ("95%" %in% colnames(x)) {
      return(as.numeric(x[, "95%"]))
    }

    if ("95%" %in% rownames(x)) {
      return(as.numeric(x["95%", ]))
    }

    if ("95" %in% colnames(x)) {
      return(as.numeric(x[, "95"]))
    }

    if ("95" %in% rownames(x)) {
      return(as.numeric(x["95", ]))
    }
  }

  if (is.atomic(x)) {
    x_names <- names(x)

    if (!is.null(x_names) && "95%" %in% x_names) {
      return(as.numeric(x["95%"]))
    }

    if (!is.null(x_names) && "95" %in% x_names) {
      return(as.numeric(x["95"]))
    }

    if (length(x) == 1) {
      return(as.numeric(x))
    }
  }

  numeric(0)
}

get_bsadf_cv95 <- function(cv, bsadf_type = "bsadf", n) {
  if (is.null(cv)) {
    stop("Critical values are missing. Pass the object returned by radf_mc_cv().")
  }

  cv95 <- numeric(0)

  if (is.list(cv) && !is.null(cv[[bsadf_type]])) {
    cv95 <- extract_cv95(cv[[bsadf_type]])
  }

  if (!length(cv95) && (is.matrix(cv) || is.data.frame(cv))) {
    if (bsadf_type %in% rownames(cv) && "95%" %in% colnames(cv)) {
      cv95 <- as.numeric(cv[bsadf_type, "95%"])
    } else if (bsadf_type %in% colnames(cv) && "95%" %in% rownames(cv)) {
      cv95 <- as.numeric(cv["95%", bsadf_type])
    } else {
      cv95 <- extract_cv95(cv)
    }
  }

  if (!length(cv95) && is.list(cv)) {
    cv_names <- names(cv)

    if (!is.null(cv_names)) {
      bsadf_matches <- cv_names[grepl(bsadf_type, cv_names, ignore.case = TRUE)]

      for (cv_name in bsadf_matches) {
        cv95 <- extract_cv95(cv[[cv_name]])
        if (length(cv95)) {
          break
        }
      }
    }
  }

  cv95 <- cv95[!is.na(cv95)]

  if (!length(cv95)) {
    stop(
      "Could not extract the 95% BSADF critical value. Run str(radf_res$cv) ",
      "to inspect the object returned by radf_mc_cv()."
    )
  }

  if (length(cv95) == 1) {
    return(rep(cv95, n))
  }

  if (length(cv95) < n) {
    rep(tail(cv95, 1), n)
  } else {
    tail(cv95, n)
  }
}

# ------------------------------------------------------------
# NEW: global GSADF statistic and its 95% critical value
# ------------------------------------------------------------

get_gsadf_stat <- function(radf_obj, gsadf_type = "gsadf") {
  g <- radf_obj[[gsadf_type]]

  if (is.null(g)) {
    stop("Could not find '", gsadf_type, "' in radf_obj.")
  }

  # first series only, consistent with the BSADF extraction below
  g <- if (is.matrix(g) || is.data.frame(g)) {
    unlist(g[1, 1])
  } else {
    g[1]
  }

  g <- as.numeric(g)

  if (length(g) != 1 || is.na(g)) {
    stop("Could not extract a valid GSADF statistic from radf_obj.")
  }

  g
}

get_gsadf_cv95 <- function(cv, gsadf_type = "gsadf") {
  if (is.null(cv)) {
    stop("Critical values are missing. Pass the object returned by radf_mc_cv().")
  }

  cv95 <- numeric(0)

  if (is.list(cv)) {
    cv_names <- names(cv)

    if (!is.null(cv_names)) {
      gsadf_matches <- cv_names[grepl(gsadf_type, cv_names, ignore.case = TRUE)]

      for (cv_name in gsadf_matches) {
        cv95 <- extract_cv95(cv[[cv_name]])
        if (length(cv95)) {
          break
        }
      }
    }
  }

  if (!length(cv95) && (is.matrix(cv) || is.data.frame(cv))) {
    if (gsadf_type %in% rownames(cv) && "95%" %in% colnames(cv)) {
      cv95 <- as.numeric(cv[gsadf_type, "95%"])
    } else if (gsadf_type %in% colnames(cv) && "95%" %in% rownames(cv)) {
      cv95 <- as.numeric(cv["95%", gsadf_type])
    }
  }

  cv95 <- cv95[!is.na(cv95)]

  if (!length(cv95)) {
    stop(
      "Could not extract the 95% GSADF critical value. Run str(radf_res$cv) ",
      "to inspect the object returned by radf_mc_cv()."
    )
  }

  tail(cv95, 1)
}

detect_bubbles <- function(price_df,
                           radf_obj,
                           cv,
                           price_col = "Close",
                           date_col = "Date",
                           bsadf_type = "bsadf",
                           window = 5,
                           persistence = 0.8,
                           min_duration = 2,
                           gsadf_type = "gsadf",
                           require_gsadf_rejection = TRUE) {

  if (!all(c(price_col, date_col) %in% names(price_df))) {
    stop("price_df must contain the selected price and date columns.")
  }

  if (window < 1) {
    stop("window must be at least 1.")
  }

  if (persistence <= 0 || persistence > 1) {
    stop("persistence must be greater than 0 and less than or equal to 1.")
  }

  if (is.null(min_duration)) {
    min_duration <- 1
  }

  if (min_duration < 1) {
    stop("min_duration must be at least 1.")
  }

  bsadf_raw <- radf_obj[[bsadf_type]]

  if (is.null(bsadf_raw)) {
    stop("Could not find '", bsadf_type, "' in radf_obj.")
  }

  bsadf_series <- if (is.matrix(bsadf_raw) || is.data.frame(bsadf_raw)) {
    as.numeric(bsadf_raw[, 1])
  } else {
    as.numeric(bsadf_raw)
  }

  bsadf_series <- bsadf_series[!is.na(bsadf_series)]
  n <- length(bsadf_series)

  if (n == 0) {
    stop("BSADF extraction failed.")
  }

  dates <- as.Date(price_df[[date_col]])

  if (length(dates) < n) {
    stop("The price data has fewer dates than the BSADF series.")
  }

  cv95 <- get_bsadf_cv95(
    cv,
    bsadf_type = bsadf_type,
    n = n
  )

  # ============================================================
  # STAGE 0 (NEW): GLOBAL GSADF TEST
  # BSADF date-stamping is only interpreted as bubbles if the
  # global GSADF statistic rejects at the 95% level.
  # ============================================================

  gsadf_stat   <- get_gsadf_stat(radf_obj, gsadf_type = gsadf_type)
  gsadf_cv95   <- get_gsadf_cv95(cv, gsadf_type = gsadf_type)
  gsadf_reject <- isTRUE(gsadf_stat > gsadf_cv95)

  results <- data.frame(
    Date  = tail(dates, n),
    BSADF = bsadf_series,
    CV95  = cv95
  )

  # ============================================================
  # STAGE 1: RAW EXPLOSIVENESS
  # ============================================================

  results$explosive <- results$BSADF > results$CV95

  # ============================================================
  # STAGE 2: 80% PERSISTENCE
  # ============================================================

  # Number of explosive observations required within the window
  required_explosive <- ceiling(window * persistence)

  # Rolling proportion of explosive observations
  results$persistence_ratio <- zoo::rollapply(
    results$explosive,
    width = window,
    FUN = mean,
    align = "right",
    fill = NA
  )

  # Persistent signal requires at least the specified proportion
  results$persistent <- (
    results$persistence_ratio >= persistence
  )

  # Observations before the first complete window cannot satisfy
  # the persistence criterion
  results$persistent[is.na(results$persistent)] <- FALSE

  # ============================================================
  # STAGE 3: GROUP CONSECUTIVE PERSISTENT SIGNALS
  # ============================================================

  results$group <- cumsum(
    c(TRUE, diff(results$persistent) != 0)
  )

  if (any(results$persistent)) {

    persistent_episodes <- results %>%
      dplyr::group_by(group, persistent) %>%
      dplyr::filter(persistent == TRUE) %>%
      dplyr::summarise(
        StartDate = min(Date),
        EndDate   = max(Date),
        PeakDate  = Date[which.max(BSADF)],
        Duration  = dplyr::n(),
        MaxBSADF  = max(BSADF),
        .groups   = "drop"
      )

  } else {

    # Same columns as the non-empty case, without the min()/max()
    # on empty vectors warning
    persistent_episodes <- dplyr::tibble(
      group      = integer(),
      persistent = logical(),
      StartDate  = as.Date(character()),
      EndDate    = as.Date(character()),
      PeakDate   = as.Date(character()),
      Duration   = integer(),
      MaxBSADF   = numeric()
    )
  }

  # ============================================================
  # STAGE 4: MINIMUM EPISODE DURATION
  # ============================================================

  bubbles_df <- persistent_episodes[
    persistent_episodes$Duration >= min_duration,
  ]

  # Episodes that pass stages 1-4 regardless of the GSADF gate
  bubbles_ungated <- bubbles_df

  # ============================================================
  # STAGE 5 (NEW): GSADF GATE
  # No global rejection -> no bubbles reported. The crossings are
  # kept in bubbles_ungated as unsupported candidate episodes.
  # ============================================================

  if (require_gsadf_rejection && !gsadf_reject) {

    if (nrow(bubbles_ungated) > 0) {
      message(sprintf(
        "GSADF = %.3f <= 95%% CV = %.3f (no rejection): %d candidate episode(s) not reported as bubbles.",
        gsadf_stat, gsadf_cv95, nrow(bubbles_ungated)
      ))
    }

    bubbles_df <- bubbles_df[0, ]
  }

  list(
    bubbles = bubbles_df,
    explosive_episodes = persistent_episodes,
    series = results,
    cv95 = cv95,
    gsadf_stat = gsadf_stat,
    gsadf_cv95 = gsadf_cv95,
    gsadf_reject = gsadf_reject,
    bubbles_ungated = bubbles_ungated
  )
}