# =============================================================================
# 02_join_stations.R
# Turn station-level Christmas Day observations into one long record per
# place ("community record"), joining stations that moved or changed ID.
#
# Input:  data-raw/xmas_daily_bc.csv, data-raw/stations_bc.csv (from 01_)
# Output: data/xmas_records.csv     one row per record per year observed
#         data/record_stations.csv  which station IDs make up each record
#         data/join_agreement.csv   agreement between joined stations in
#                                   years when both reported
#
# Run from the project folder, in Terminal:  Rscript R/02_join_stations.R
#
# Decisions (also set out on the Methods page):
# - Study period: 25 December 1955 to 25 December 2025, matching the start
#   of ECCC's published white Christmas statistics.
# - A year counts as observed only if snow on the ground was recorded.
#   Missing values are never treated as zero and are not imputed.
# - Trace snow (flag "T", under 0.5 cm) is recorded as 0 cm and stays 0 cm.
# - Joining: stations are grouped around an "anchor" station, taken in order
#   of how many Christmases each observed. A station joins an anchor's record
#   if it lies within 10 km and within 100 m of elevation of the anchor.
#   Each station joins at most one record, and stations are never chained
#   (every member must be close to the anchor itself).
# - When two stations in a record both reported in the same year, the
#   anchor's value is used, then the member with the longer record.
# - A record is kept for analysis if it has at least 20 observed Christmases.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(stringr)
})

out_dir <- "data"
dir.create(out_dir, showWarnings = FALSE)

first_year <- 1955
last_year  <- 2025
max_km     <- 10     # joining distance
max_dz     <- 100    # joining elevation difference (m)
min_years  <- 20     # observed Christmases needed for a record to be analyzed

xmas <- read_csv("data-raw/xmas_daily_bc.csv", show_col_types = FALSE,
                 col_types = cols(CLIMATE_IDENTIFIER = "c", .default = "?"))
stations <- read_csv("data-raw/stations_bc.csv", show_col_types = FALSE,
                     col_types = cols(CLIMATE_IDENTIFIER = "c", .default = "?"))

# ---- 1. Observed station-years in the study period ----------------------------
obs <- xmas |>
  filter(between(LOCAL_YEAR, first_year, last_year), !is.na(SNOW_ON_GROUND)) |>
  transmute(id = CLIMATE_IDENTIFIER, year = LOCAL_YEAR,
            depth_cm = SNOW_ON_GROUND, depth_flag = SNOW_ON_GROUND_FLAG,
            new_snow_cm = TOTAL_SNOW, mean_temp_c = MEAN_TEMPERATURE)

# One row per station with at least one observed Christmas
stn <- obs |>
  count(id, name = "n_obs") |>
  left_join(stations |> select(id = CLIMATE_IDENTIFIER, name = STATION_NAME,
                               elev_m = ELEVATION, lon, lat),
            by = "id") |>
  arrange(desc(n_obs), id)
stopifnot(!anyNA(stn$lon), !anyNA(stn$lat))

# Great-circle distance in km (haversine)
km <- function(lon1, lat1, lon2, lat2) {
  rad <- pi / 180
  a <- sin((lat2 - lat1) * rad / 2)^2 +
       cos(lat1 * rad) * cos(lat2 * rad) * sin((lon2 - lon1) * rad / 2)^2
  2 * 6371 * asin(sqrt(a))
}

# ---- 2. Group stations into records --------------------------------------------
stn$record <- NA_character_
for (i in seq_len(nrow(stn))) {
  if (!is.na(stn$record[i])) next            # already joined to an anchor
  near <- is.na(stn$record) &
    km(stn$lon[i], stn$lat[i], stn$lon, stn$lat) <= max_km &
    (abs(stn$elev_m - stn$elev_m[i]) <= max_dz | is.na(stn$elev_m))
  stn$record[near] <- stn$id[i]              # the record takes the anchor's ID
}

record_stations <- stn |>
  group_by(record) |>
  mutate(role = if_else(id == record, "anchor", "joined"),
         priority = rank(-(id == record) * 1e6 - n_obs, ties.method = "first"),
         km_from_anchor = km(lon[id == record], lat[id == record], lon, lat),
         dz_from_anchor = elev_m - elev_m[id == record]) |>
  ungroup()

# ---- 3. One value per record per year -------------------------------------------
records <- obs |>
  inner_join(record_stations |> select(id, record, priority), by = "id") |>
  group_by(record, year) |>
  slice_min(priority, n = 1) |>
  ungroup() |>
  rename(source_id = id) |>
  select(-priority)

# Agreement between stations in the same record in years they both reported
# (white Christmas at 2 cm, yes or no). This checks that joining is sensible.
pairs <- obs |>
  inner_join(record_stations |> select(id, record), by = "id") |>
  mutate(white = depth_cm >= 2)
agreement <- pairs |>
  inner_join(pairs, by = c("record", "year"), suffix = c("_a", "_b"),
             relationship = "many-to-many") |>
  filter(id_a < id_b) |>
  summarise(n_years = n(),
            agree = sum(white_a == white_b),
            pct_agree = 100 * agree / n_years,
            median_abs_diff_cm = median(abs(depth_cm_a - depth_cm_b)),
            .by = c(record, id_a, id_b))

# ---- 4. Keep records with enough years, and name them ------------------------
# A plain place name from the anchor station's name, for example
# "PRINCE GEORGE A" -> "Prince George". Edit by hand later if needed.
clean_name <- function(x) {
  x |>
    str_replace_all("INT'L|INTL|AIRPORT|\\bAUTO\\b|\\bCS\\b|\\bA\\b|\\bCDA\\b|\\bRCS\\b", "") |>
    str_squish() |>
    str_to_title()
}

record_summary <- records |>
  summarise(n_obs = n(), first_obs = min(year), last_obs = max(year),
            n_stations = n_distinct(source_id), .by = record) |>
  left_join(stn |> select(record = id, anchor_name = name, elev_m, lon, lat),
            by = "record") |>
  mutate(place = clean_name(anchor_name),
         analyzed = n_obs >= min_years)

kept <- record_summary |> filter(analyzed)

write_csv(records |> semi_join(kept, by = "record") |>
            left_join(kept |> select(record, place), by = "record") |>
            relocate(record, place),
          file.path(out_dir, "xmas_records.csv"))
write_csv(record_stations |> semi_join(kept, by = "record") |>
            select(record, id, name, role, n_obs, elev_m, lon, lat,
                   km_from_anchor, dz_from_anchor),
          file.path(out_dir, "record_stations.csv"))
write_csv(agreement |> semi_join(kept, by = "record"),
          file.path(out_dir, "join_agreement.csv"))
write_csv(record_summary, file.path(out_dir, "record_summary.csv"))

# ---- Summary --------------------------------------------------------------------
ag <- agreement |> semi_join(kept, by = "record")
message(
  nrow(stn), " stations observed at least one Christmas in ", first_year, " to ",
  last_year, "; grouped into ", nrow(record_summary), " records, of which ",
  nrow(kept), " have ", min_years, " or more observed Christmases.\n",
  "Joined stations agreed on white or not in ",
  round(100 * sum(ag$agree) / sum(ag$n_years), 1), "% of ",
  sum(ag$n_years), " overlapping station-years."
)
