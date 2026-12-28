# ============================================================
# Build aligned monthly TCI / bubble-intensity data for script 08
# ============================================================
# Run this in the same R session after the asset pipelines have created:
#   ilu_result, lyc_result, mp_result, remx_result, china_result,
#   ilu_dy, lyc_dy, mp_dy, remx_dy
#
# The output uses each system's available rolling-TCI dates, with the
# configured sample end enforced. MP keeps its own listing-date start.
# China and own-market intensity are fractions of calendar days, matching
# the main overlap analysis. Script 08 consumes System, Month, TCI, and
# china_intensity; own_intensity is included for inspection.

library(dplyr)
library(purrr)
library(lubridate)

source("R/00_Date_Config.R", encoding = "UTF-8")
source("R/07_BubbleSpillover_Overlap.R", encoding = "UTF-8")

required_objects <- c(
  "ilu_result", "lyc_result", "mp_result", "remx_result", "china_result",
  "ilu_dy", "lyc_dy", "mp_dy", "remx_dy"
)
missing_objects <- required_objects[
  !vapply(required_objects, exists, logical(1), inherits = TRUE)
]
if (length(missing_objects)) {
  stop(
    "Run the asset pipelines first; missing objects: ",
    paste(missing_objects, collapse = ", ")
  )
}

systems <- list(
  "ILU.AX" = list(dy = ilu_dy, equity = ilu_result),
  "LYC.AX" = list(dy = lyc_dy, equity = lyc_result),
  "MP" = list(dy = mp_dy, equity = mp_result),
  "REMX" = list(dy = remx_dy, equity = remx_result)
)
china_bubbles <- validate_bubbles(china_result$radf$bubbles)

aligned <- imap_dfr(systems, function(parts, system_name) {
  rolling <- parts$dy$rolling$data
  if (is.null(rolling) || !all(c("Date", "TCI") %in% names(rolling))) {
    stop("Rolling TCI data with Date and TCI is missing for ", system_name)
  }

  equity_bubbles <- validate_bubbles(parts$equity$bubbles)
  lower_bound <- if (system_name == "MP") {
    listing_date_for("MP")
  } else {
    SAMPLE_START
  }

  rolling <- rolling %>%
    mutate(Date = as_date_safe(Date)) %>%
    filter(
      !is.na(Date), is.finite(TCI),
      Date >= lower_bound, Date <= SAMPLE_END
    ) %>%
    arrange(Date) %>%
    mutate(Month = floor_date(Date, "month")) %>%
    group_by(Month) %>%
    slice_tail(n = 1) %>%
    ungroup()

  tibble(
    System = system_name,
    Month = rolling$Month,
    TCI = rolling$TCI,
    own_intensity = compute_bubble_intensity(rolling$Month, equity_bubbles),
    china_intensity = compute_bubble_intensity(rolling$Month, china_bubbles)
  )
}) %>%
  arrange(System, Month)

if (nrow(aligned) == 0) stop("No aligned rolling-TCI observations remain.")

output_path <- "dataset/processed/aligned_bubble_tci_all_systems.csv"
dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
write.csv(aligned, output_path, row.names = FALSE)

cat("Wrote:", output_path, "\n")
print(aligned %>% group_by(System) %>% summarise(
  n = n(), first_month = min(Month), last_month = max(Month),
  china_bubble_months = sum(china_intensity > 0), .groups = "drop"
))
