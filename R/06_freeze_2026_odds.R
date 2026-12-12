# =============================================================================
# 06_freeze_2026_odds.R
# Freezes the white Christmas odds as published (1955 to 2025 records), before
# 25 December 2026, so they can be scored against what happened in 2026 without
# any choice being made after the outcome is known.
#
# Run once, before 25 December 2026, then commit the output. Do not re-run
# after that date: the frozen file is the forecast being scored.
#
# Input:  data/results_places.csv (from R/03_analysis.R)
#         data/xmas_records.csv   (which station supplied each year)
# Output: data/forecast_2026_frozen.csv
#
# Scoring plan: notes/scoring_plan_2026.md
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

places <- read_csv("data/results_places.csv",
                   col_types = cols(record = "c", .default = "?"))
recs   <- read_csv("data/xmas_records.csv",
                   col_types = cols(record = "c", source_id = "c", .default = "?"))

# The station that supplied each place's most recent Christmas. In 2026 the
# outcome is read from this station first (see the scoring plan).
latest_station <- recs |>
  filter(!is.na(depth_cm)) |>
  slice_max(year, n = 1, by = record, with_ties = FALSE) |>
  select(record, latest_station = source_id, latest_year = year)

frozen <- places |>
  left_join(latest_station, by = "record") |>
  transmute(
    record, place, elev_m, lon, lat,
    n_obs, n_white, first_obs, last_obs,
    latest_station, latest_year,
    # Main forecast: share of observed Christmases that were white, 1955 to 2025
    p_main = pct / 100,
    # Secondary forecast: share white in 1991 to 2025 only (NA if no years)
    p_recent = pct_late / 100,
    n_recent = n_late
  ) |>
  arrange(place)

# Fixed baseline for the Brier skill score: one probability for every place,
# the pooled share of all observed place-Christmases that were white.
p_baseline <- sum(frozen$n_white) / sum(frozen$n_obs)
frozen$p_baseline <- p_baseline

frozen$frozen_on <- as.character(Sys.Date())

stopifnot(nrow(frozen) == nrow(places), !anyNA(frozen$p_main))
write_csv(frozen, "data/forecast_2026_frozen.csv")

cat("Frozen odds for", nrow(frozen), "places on", as.character(Sys.Date()), "\n")
cat("Baseline probability (pooled):", round(p_baseline, 3), "\n")
cat("Places with a Christmas recorded since 2020:",
    sum(frozen$latest_year >= 2020), "\n")
