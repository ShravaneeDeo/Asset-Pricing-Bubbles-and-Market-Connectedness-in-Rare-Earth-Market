# ============================================================
# 00_Config.R -- shared sample window and raw-data policy
# ============================================================

SAMPLE_START <- as.Date("2016-07-04")
SAMPLE_END   <- as.Date("2026-07-31")

# MP listed in November 2020; this is the first full Friday-ended week
# used for its weekly price series. Adjust if min(mp_result$data$Date)
# from the validated listing history indicates a different first week.
SERIES_START <- list(MP = as.Date("2020-11-20"))

# MP began trading on the NYSE on 2020-11-18. Keep this separate from
# SERIES_START, which is the first complete Friday-ended week for weekly RADF.
SERIES_LISTING_DATE <- list(MP = as.Date("2020-11-18"))

sample_start_for <- function(ticker) {
  if (ticker %in% names(SERIES_START)) SERIES_START[[ticker]] else SAMPLE_START
}

listing_date_for <- function(ticker) {
  if (ticker %in% names(SERIES_LISTING_DATE)) {
    SERIES_LISTING_DATE[[ticker]]
  } else {
    sample_start_for(ticker)
  }
}

USE_CACHED_RAW <- TRUE
RAW_DATA_DIR <- "dataset/raw"

