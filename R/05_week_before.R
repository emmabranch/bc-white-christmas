# =============================================================================
# 05_week_before.R
# "Snow a week before": how well does snow on the ground on 18 December
# predict a white Christmas? Treated like a screening test.
#
#   Test positive:  snow on the ground >= 2 cm on 18 December
#   Outcome:        white Christmas (>= 2 cm on 25 December)
#
# Measures: sensitivity, specificity, positive predictive value (PPV), and
# negative predictive value (NPV), BC-wide and by elevation band, plus PPV and
# NPV for each place.
#
# Input:  data/xmas_records.csv (02_), data/record_summary.csv (02_),
#         data-raw/dec18_daily_bc.csv (01_)
# Output: data/results_week_before.csv         BC-wide and by elevation band
#         data/results_week_before_places.csv  one row per place
#
# Run from the project folder, in Terminal:  Rscript R/05_week_before.R
#
# Decisions:
# - Both days must come from the same station in the same year (the station
#   that supplied the Christmas value for that place), so a "test" and its
#   "outcome" are never taken from two different stations.
# - Years with either day missing are left out.
# - Confidence intervals: place-years from one place are not independent, so
#   the BC-wide and band CIs come from a cluster bootstrap (2,000 resamples of
#   places, percentile intervals). Per-place CIs use the Wilson interval.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
})

set.seed(20261218)
n_boot <- 2000

records <- read_csv("data/xmas_records.csv", show_col_types = FALSE,
                    col_types = cols(record = "c", source_id = "c", .default = "?"))
summary_rec <- read_csv("data/record_summary.csv", show_col_types = FALSE,
                        col_types = cols(record = "c", .default = "?"))
dec18 <- read_csv("data-raw/dec18_daily_bc.csv", show_col_types = FALSE,
                  col_types = cols(CLIMATE_IDENTIFIER = "c", .default = "?")) |>
  filter(!is.na(SNOW_ON_GROUND)) |>
  transmute(source_id = CLIMATE_IDENTIFIER, year = LOCAL_YEAR, depth18_cm = SNOW_ON_GROUND)

d <- records |>
  inner_join(dec18, by = c("source_id", "year")) |>
  left_join(summary_rec |> select(record, elev_m), by = "record") |>
  mutate(test = depth18_cm >= 2,
         white = depth_cm >= 2,
         elev_band = cut(elev_m, c(-Inf, 100, 500, 1000, Inf), right = FALSE,
                         labels = c("Under 100 m", "100 to 499 m",
                                    "500 to 999 m", "1,000 m and over")))

# ---- Helpers ---------------------------------------------------------------------
wilson <- function(x, n, z = qnorm(0.975)) {
  p <- x / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(lcl = 100 * (centre - half), ucl = 100 * (centre + half))
}

# The four test measures (as percentages) from a data frame of place-years
measures <- function(x) {
  tp <- sum(x$test & x$white);  fp <- sum(x$test & !x$white)
  fn <- sum(!x$test & x$white); tn <- sum(!x$test & !x$white)
  c(sensitivity = 100 * tp / (tp + fn), specificity = 100 * tn / (tn + fp),
    ppv = 100 * tp / (tp + fp), npv = 100 * tn / (tn + fn),
    prevalence = 100 * (tp + fn) / nrow(x))
}

# Cluster bootstrap: resample places with replacement, keep all their years
boot_ci <- function(x) {
  ids <- unique(x$record)
  by_place <- split(x, x$record)
  reps <- replicate(n_boot, {
    pick <- sample(ids, length(ids), replace = TRUE)
    measures(bind_rows(by_place[pick]))
  })
  apply(reps, 1, quantile, probs = c(0.025, 0.975), na.rm = TRUE)
}

summarise_group <- function(x, label) {
  est <- measures(x)
  ci <- boot_ci(x)
  tibble(group = label,
         measure = names(est), estimate = unname(est),
         lcl = ci[1, ], ucl = ci[2, ],
         n_years = nrow(x), n_places = n_distinct(x$record),
         tp = sum(x$test & x$white), fp = sum(x$test & !x$white),
         fn = sum(!x$test & x$white), tn = sum(!x$test & !x$white))
}

# ---- BC-wide and by elevation band ----------------------------------------------------
# Predictive values depend on how common white Christmases are, so they are
# shown by elevation band too: the same test has a lower PPV where white
# Christmases are rare (the coast) and a lower NPV where they are common.
overall <- bind_rows(
  summarise_group(d, "All places"),
  map(levels(d$elev_band), \(b) summarise_group(filter(d, elev_band == b), b)) |> list_rbind()
)
write_csv(overall, "data/results_week_before.csv")

# ---- Each place ----------------------------------------------------------------------------
places <- d |>
  summarise(n_pos = sum(test), white_if_pos = sum(test & white),
            n_neg = sum(!test), green_if_neg = sum(!test & !white),
            .by = record) |>
  mutate(ppv = 100 * white_if_pos / n_pos,
         npv = 100 * green_if_neg / n_neg)
places <- places |>
  bind_cols(map2(places$white_if_pos, places$n_pos, wilson) |> bind_rows() |>
              rename(ppv_lcl = lcl, ppv_ucl = ucl)) |>
  bind_cols(map2(places$green_if_neg, places$n_neg, wilson) |> bind_rows() |>
              rename(npv_lcl = lcl, npv_ucl = ucl))
write_csv(places, "data/results_week_before_places.csv")

# ---- Summary ----------------------------------------------------------------------------
message(nrow(d), " place-years with both days recorded, at ", n_distinct(d$record), " places")
print(overall |> select(group, measure, estimate, lcl, ucl, n_years) |>
        mutate(across(where(is.numeric), \(v) round(v, 1))), n = 30)
