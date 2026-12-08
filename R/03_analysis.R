# =============================================================================
# 03_analysis.R
# White Christmas odds by place, change by decade, sensitivity analyses,
# El Niño and La Niña, the "perfect Christmas", and elevation.
#
# Input:  data/xmas_records.csv, data/record_summary.csv (from 02_)
#         NOAA Climate Prediction Center Oceanic Niño Index (downloaded here;
#         US government work, public domain)
# Output (all in data/):
#   results_places.csv        one row per place: proportions with 95% CIs
#   results_decades.csv       rate ratios by decade, main and sensitivity models
#   results_periods.csv       1991 to 2025 compared with 1961 to 1990
#   results_enso.csv          La Niña and El Niño compared with neutral years
#   results_elevation.csv     rate ratios by elevation band
#   results_bc_by_year.csv    share of observed places with a white Christmas
#   oni_ond.csv               ONI for October to December of each year
#
# Run from the project folder, in Terminal:  Rscript R/03_analysis.R
#
# Methods in brief (full text on the Methods page):
# - Outcome: a white Christmas is snow on the ground >= 2 cm on 25 December
#   (ECCC's definition). Sensitivity threshold: >= 1 cm.
# - Proportions use Wilson score 95% confidence intervals.
# - Rate ratios (RR) for a yes/no outcome come from Poisson regression with
#   cluster-robust (sandwich) standard errors, clustered by place ("modified
#   Poisson", Zou 2004). Models that compare years include a fixed effect for
#   each place, so each place is compared only with itself and a change in
#   which stations report cannot pass for a change in climate.
# - Places where every observed Christmas was white, or none was, carry no
#   information about change within a place and drop out of fixed-effects
#   models. They are still shown on the map.
# - The robust variance is computed in base R below (no extra packages).
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
})

out_dir <- "data"

records <- read_csv("data/xmas_records.csv", show_col_types = FALSE,
                    col_types = cols(record = "c", source_id = "c", .default = "?"))
summary_rec <- read_csv("data/record_summary.csv", show_col_types = FALSE,
                        col_types = cols(record = "c", .default = "?")) |>
  filter(analyzed)

d <- records |>
  left_join(summary_rec |> select(record, elev_m, lon, lat), by = "record") |>
  mutate(
    white   = as.integer(depth_cm >= 2),
    white1  = as.integer(depth_cm >= 1),
    # Perfect Christmas: white, and measurable new snow (>= 0.2 cm) that day.
    # Missing when new snow was not recorded.
    perfect = if_else(is.na(new_snow_cm), NA_integer_,
                      as.integer(depth_cm >= 2 & new_snow_cm >= 0.2)),
    decade  = factor(paste0(10 * (year %/% 10), "s")),
    period  = case_when(year <= 1960 ~ "1955 to 1960",
                        year <= 1990 ~ "1961 to 1990",
                        TRUE         ~ "1991 to 2025")
  )

# ---- Helpers ---------------------------------------------------------------------

# Wilson score interval for a proportion x / n
wilson <- function(x, n, z = qnorm(0.975)) {
  p <- x / n
  centre <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  tibble(pct = 100 * p, lcl = 100 * (centre - half), ucl = 100 * (centre + half))
}

# Modified Poisson: Poisson GLM with cluster-robust standard errors.
# Returns rate ratios with 95% CIs for the terms that match `keep`.
robust_rr <- function(formula, data, cluster, keep) {
  data <- data |> filter(if_all(all.vars(formula), ~ !is.na(.x)))
  fit <- glm(formula, family = poisson(link = "log"), data = data)
  X <- model.matrix(fit)
  ok <- !is.na(coef(fit))                     # drop aliased columns
  X <- X[, ok, drop = FALSE]
  r <- data[[all.vars(formula)[1]]] - fitted(fit)
  bread <- solve(crossprod(X, X * fitted(fit)))
  scores <- rowsum(X * r, data[[cluster]])    # sum of scores within each place
  G <- nrow(scores)
  meat <- crossprod(scores) * G / (G - 1)     # small-sample correction
  V <- bread %*% meat %*% bread
  b <- coef(fit)[ok]; se <- sqrt(diag(V))
  tibble(term = names(b), log_rr = b, se = se) |>
    filter(grepl(keep, term)) |>
    mutate(rr = exp(log_rr), lcl = exp(log_rr - 1.96 * se),
           ucl = exp(log_rr + 1.96 * se),
           p_value = 2 * pnorm(-abs(log_rr / se)),
           n_obs = nrow(data), n_places = G)
}

# Places with both white and non-white Christmases (informative for
# within-place comparisons)
informative <- function(data, outcome) {
  data |> group_by(record) |>
    filter(n_distinct(.data[[outcome]]) > 1) |> ungroup()
}

# ---- 1. Proportions by place -----------------------------------------------
places <- d |>
  summarise(n_obs = n(), n_white = sum(white), n_white1 = sum(white1),
            n_perfect_obs = sum(!is.na(perfect)),
            n_perfect = sum(perfect, na.rm = TRUE),
            median_depth_cm = median(depth_cm),
            first_obs = min(year), last_obs = max(year),
            n_early = sum(year <= 1990), white_early = sum(white[year <= 1990]),
            n_late = sum(year >= 1991), white_late = sum(white[year >= 1991]),
            .by = c(record, place, elev_m, lon, lat)) |>
  mutate(
    bind_cols(wilson(n_white, n_obs)),
    bind_cols(wilson(n_white1, n_obs) |> rename_with(~ paste0(.x, "_1cm"))),
    bind_cols(wilson(n_perfect, n_perfect_obs) |> rename_with(~ paste0(.x, "_perfect"))),
    bind_cols(wilson(white_late, n_late) |> rename_with(~ paste0(.x, "_late"))),
    bind_cols(wilson(white_early, n_early) |> rename_with(~ paste0(.x, "_early"))),
    # Per-place change is shown only with at least 10 Christmases in each
    # period, and not when either period has no white Christmases (the ratio
    # is then undefined or infinite)
    rr_place = if_else(n_early >= 10 & n_late >= 10 & white_early > 0 & white_late > 0,
                       (white_late / n_late) / (white_early / n_early), NA_real_),
    se_place = sqrt(1 / white_late - 1 / n_late + 1 / white_early - 1 / n_early),
    rr_place_lcl = rr_place * exp(-1.96 * se_place),
    rr_place_ucl = rr_place * exp(1.96 * se_place)
  ) |>
  select(-se_place) |>
  arrange(place)

write_csv(places, file.path(out_dir, "results_places.csv"))

# ---- 2. Change by decade (main model and sensitivity analyses) ------------------
# Reference decade: the 1960s. Decades: 1950s (1955 to 1959 only) to the
# 2020s (2020 to 2025 only).
d <- d |> mutate(decade = relevel(decade, ref = "1960s"))

# Balanced panel: places with at least 5 observed Christmases in every
# decade from the 1960s to the 2010s
balanced_ids <- d |>
  filter(decade %in% c("1960s", "1970s", "1980s", "1990s", "2000s", "2010s")) |>
  count(record, decade) |>
  filter(n >= 5) |>
  count(record) |>
  filter(n == 6) |>
  pull(record)

decade_models <- list(
  "Main: 2 cm, all places"          = list(data = d, y = "white"),
  "Sensitivity: 1 cm threshold"     = list(data = d, y = "white1"),
  "Sensitivity: balanced panel"     = list(data = filter(d, record %in% balanced_ids), y = "white"),
  # Single stations: only years observed by the anchor station itself
  "Sensitivity: anchor station only" = list(data = filter(d, source_id == record), y = "white")
)

decades <- imap(decade_models, function(m, label) {
  dat <- informative(m$data, m$y)
  robust_rr(as.formula(paste(m$y, "~ decade + factor(record)")),
            dat, cluster = "record", keep = "^decade") |>
    mutate(model = label, decade = sub("^decade", "", term))
}) |>
  list_rbind()

# Add the reference rows (RR = 1) so charts can show them
decades <- bind_rows(
  decades,
  distinct(decades, model, n_obs, n_places) |>
    mutate(decade = "1960s", rr = 1, lcl = 1, ucl = 1)
) |>
  arrange(model, decade) |>
  select(model, decade, rr, lcl, ucl, p_value, n_obs, n_places)

write_csv(decades, file.path(out_dir, "results_decades.csv"))

# ---- 3. 1991 to 2025 compared with 1961 to 1990 ----------------------------------
d_per <- d |> filter(period != "1955 to 1960") |>
  mutate(late = as.integer(period == "1991 to 2025"))

period_models <- list(
  "Main: 2 cm, all places"           = list(data = d_per, y = "white"),
  "Sensitivity: 1 cm threshold"      = list(data = d_per, y = "white1"),
  "Sensitivity: balanced panel"      = list(data = filter(d_per, record %in% balanced_ids), y = "white"),
  "Sensitivity: anchor station only" = list(data = filter(d_per, source_id == record), y = "white")
)

periods <- imap(period_models, function(m, label) {
  dat <- informative(m$data, m$y)
  robust_rr(as.formula(paste(m$y, "~ late + factor(record)")),
            dat, cluster = "record", keep = "^late$") |>
    mutate(model = label)
}) |>
  list_rbind() |>
  select(model, rr, lcl, ucl, p_value, n_obs, n_places)

write_csv(periods, file.path(out_dir, "results_periods.csv"))

# ---- 4. El Niño and La Niña -------------------------------------------------------
# ONI for October to December (season "OND") of the Christmas year: the
# ENSO state in the weeks before 25 December. La Niña: ONI <= -0.5;
# El Niño: ONI >= 0.5; otherwise neutral (NOAA's thresholds).
oni <- read_table("https://www.cpc.ncep.noaa.gov/data/indices/oni.ascii.txt",
                  show_col_types = FALSE) |>
  filter(SEAS == "OND") |>
  transmute(year = YR, oni = ANOM,
            enso = case_when(oni <= -0.5 ~ "La Niña", oni >= 0.5 ~ "El Niño",
                             TRUE ~ "Neutral"))
write_csv(oni, file.path(out_dir, "oni_ond.csv"))

d_enso <- d |>
  inner_join(oni, by = "year") |>
  mutate(enso = relevel(factor(enso), ref = "Neutral"))

enso <- bind_rows(
  robust_rr(white ~ enso + decade + factor(record), informative(d_enso, "white"),
            cluster = "record", keep = "^enso") |>
    mutate(model = "Main: 2 cm, adjusted for decade"),
  robust_rr(white1 ~ enso + decade + factor(record), informative(d_enso, "white1"),
            cluster = "record", keep = "^enso") |>
    mutate(model = "Sensitivity: 1 cm threshold")
) |>
  mutate(phase = sub("^enso", "", term)) |>
  select(model, phase, rr, lcl, ucl, p_value, n_obs, n_places)

# La Niña compared directly with El Niño, from the same main model
d_le <- informative(d_enso, "white") |> mutate(enso = relevel(enso, ref = "El Niño"))
enso <- bind_rows(
  enso,
  robust_rr(white ~ enso + decade + factor(record), d_le,
            cluster = "record", keep = "^ensoLa") |>
    transmute(model = "Main: La Niña compared with El Niño", phase = "La Niña",
              rr, lcl, ucl, p_value, n_obs, n_places)
)

# Raw proportions by phase, for plain-language reporting
enso_raw <- d_enso |>
  summarise(n_obs = n(), n_white = sum(white), .by = enso) |>
  mutate(bind_cols(wilson(n_white, n_obs)))

write_csv(enso, file.path(out_dir, "results_enso.csv"))
write_csv(enso_raw, file.path(out_dir, "results_enso_raw.csv"))

# ---- 5. Elevation -------------------------------------------------------------------
# Between-place comparison (no place fixed effect, because elevation does not
# vary within a place). Adjusted for decade, clustered by place.
d_elev <- d |>
  mutate(elev_band = cut(elev_m, c(-Inf, 100, 500, 1000, Inf), right = FALSE,
                         labels = c("Under 100 m", "100 to 499 m",
                                    "500 to 999 m", "1,000 m and over")))
elevation <- robust_rr(white ~ elev_band + decade, d_elev,
                       cluster = "record", keep = "^elev_band") |>
  mutate(band = sub("^elev_band", "", term)) |>
  select(band, rr, lcl, ucl, p_value, n_obs, n_places)
elevation <- bind_rows(
  tibble(band = "Under 100 m", rr = 1, lcl = 1, ucl = 1),
  elevation
)
elev_raw <- d_elev |>
  summarise(n_places = n_distinct(record), n_obs = n(), n_white = sum(white),
            .by = elev_band) |>
  mutate(bind_cols(wilson(n_white, n_obs))) |>
  rename(band = elev_band)
elevation <- left_join(elevation, elev_raw |> select(band, pct, pct_lcl = lcl, pct_ucl = ucl,
                                                     places = n_places),
                       by = "band")

write_csv(elevation, file.path(out_dir, "results_elevation.csv"))

# ---- 6. BC-wide share by year (for the hero stripes and context) -------------------
by_year <- d |>
  summarise(n_places = n(), n_white = sum(white), .by = year) |>
  mutate(pct_white = 100 * n_white / n_places) |>
  arrange(year)
write_csv(by_year, file.path(out_dir, "results_bc_by_year.csv"))

# ---- Summary ----------------------------------------------------------------------
message("Places analyzed: ", nrow(places), "; observed Christmases: ", nrow(d))
message("Balanced panel: ", length(balanced_ids), " places")
print(periods, width = Inf)
print(decades |> filter(model == "Main: 2 cm, all places"), width = Inf)
print(enso, width = Inf)
print(enso_raw)
print(elevation, width = Inf)
