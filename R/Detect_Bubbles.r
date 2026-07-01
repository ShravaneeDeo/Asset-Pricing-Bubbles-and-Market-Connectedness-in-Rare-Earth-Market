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

detect_bubbles <- function(price_df,
                           radf_obj,
                           cv,
                           price_col = "Close",
                           date_col = "Date",
                           bsadf_type = "bsadf",
                           window = 10,
                           persistence = 0.8,
                           min_duration = NULL) {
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

  cv95 <- get_bsadf_cv95(cv, bsadf_type = bsadf_type, n = n)

  results <- data.frame(
    Date = tail(dates, n),
    BSADF = bsadf_series,
    CV95 = cv95
  )

  explosive <- results$BSADF > results$CV95

  if (length(explosive) != nrow(results)) {
    stop(
      "Critical-value alignment failed: explosive has ",
      length(explosive),
      " rows but the BSADF series has ",
      nrow(results),
      " rows."
    )
  }

  results$explosive <- explosive

  roll_sum <- stats::filter(
    as.numeric(results$explosive),
    rep(1, window),
    sides = 1
  )

  results$persistent <- (roll_sum / window) >= persistence
  results$persistent[is.na(results$persistent)] <- FALSE

  in_bubble <- FALSE
  start_idx <- NULL
  bubbles <- list()

  for (i in seq_len(nrow(results))) {
    persistent_now <- isTRUE(results$persistent[i])

    if (!in_bubble && persistent_now) {
      in_bubble <- TRUE
      start_idx <- i
    }

    if (in_bubble && !persistent_now) {
      end_idx <- i - 1

      if (end_idx >= start_idx) {
        idx <- start_idx:end_idx
        bubbles[[length(bubbles) + 1]] <- data.frame(
          StartDate = results$Date[start_idx],
          PeakDate = results$Date[idx][which.max(results$BSADF[idx])],
          EndDate = results$Date[end_idx],
          Duration = length(idx),
          MaxBSADF = max(results$BSADF[idx])
        )
      }

      in_bubble <- FALSE
      start_idx <- NULL
    }
  }

  if (in_bubble && !is.null(start_idx)) {
    idx <- start_idx:nrow(results)
    bubbles[[length(bubbles) + 1]] <- data.frame(
      StartDate = results$Date[start_idx],
      PeakDate = results$Date[idx][which.max(results$BSADF[idx])],
      EndDate = results$Date[nrow(results)],
      Duration = length(idx),
      MaxBSADF = max(results$BSADF[idx])
    )
  }

  bubbles_df <- if (length(bubbles)) do.call(rbind, bubbles) else data.frame()

  if (nrow(bubbles_df) > 0) {
    bubbles_df <- bubbles_df[bubbles_df$Duration >= min_duration, ]
  }

  list(
    bubbles = bubbles_df,
    series = results,
    cv95 = cv95
  )
}
