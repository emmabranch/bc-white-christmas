# =============================================================================
# 01_download.R
# Download Christmas Day (25 December) daily climate observations for every
# British Columbia station, and the BC station list, from Environment and
# Climate Change Canada (ECCC) through the MSC GeoMet OGC API.
#
# Source: https://api.weather.gc.ca/collections/climate-daily
#         https://api.weather.gc.ca/collections/climate-stations
# Licence: ECCC Data Servers End-use Licence v2.1. Redistribution is allowed
#   with this attribution: "Contains information licenced under the Data
#   Server End-use Licence of Environment and Climate Change Canada."
#
# Output (raw downloads, kept out of Git; re-run this script to refresh):
#   data-raw/xmas_daily_bc.csv   one row per station per year (25 December)
#   data-raw/dec18_daily_bc.csv  the same for 18 December, one week earlier
#                                (for the "snow a week before" analysis)
#   data-raw/stations_bc.csv     one row per BC climate station
#
# Run from the project folder, in Terminal:  Rscript R/01_download.R
# Takes about two minutes. Every BC station-year since the 1800s is downloaded,
# including years with no snow depth; the years used are chosen in 02_.
# =============================================================================

suppressPackageStartupMessages({
  library(httr2)
  library(jsonlite)
  library(dplyr)
  library(purrr)
  library(readr)
})

raw_dir <- "data-raw"
dir.create(raw_dir, showWarnings = FALSE)

api <- "https://api.weather.gc.ca/collections"
page_size <- 10000   # the API's maximum per request

# Fetch every page of a collection query. The results are sorted so that
# paging with an offset is stable (no rows skipped or repeated).
fetch_all <- function(collection, query) {
  first <- request(file.path(api, collection, "items")) |>
    req_url_query(!!!query, f = "json", limit = 1) |>
    req_retry(max_tries = 4) |>
    req_perform() |>
    resp_body_json()
  n <- first$numberMatched
  message(collection, ": ", n, " rows to download")

  offsets <- seq(0, n - 1, by = page_size)
  map(offsets, function(off) {
    resp <- request(file.path(api, collection, "items")) |>
      req_url_query(!!!query, f = "json", limit = page_size, offset = off) |>
      req_retry(max_tries = 4) |>
      req_timeout(120) |>
      req_perform() |>
      resp_body_string()
    feats <- fromJSON(resp, simplifyVector = TRUE)$features
    # Properties as columns, plus longitude and latitude from the geometry
    coords <- do.call(rbind, feats$geometry$coordinates)
    bind_cols(feats$properties, lon = coords[, 1], lat = coords[, 2])
  }) |>
    list_rbind()
}

# ---- 1. Christmas Day observations ------------------------------------------
# Snow on the ground (cm) is the morning observation. TOTAL_SNOW (cm of new
# snow that day) is kept for the "perfect Christmas" analysis.
xmas <- fetch_all("climate-daily", list(
  PROVINCE_CODE = "BC", LOCAL_MONTH = 12, LOCAL_DAY = 25,
  sortby = "CLIMATE_IDENTIFIER,LOCAL_YEAR",
  properties = paste("CLIMATE_IDENTIFIER", "STATION_NAME", "LOCAL_YEAR",
                     "SNOW_ON_GROUND", "SNOW_ON_GROUND_FLAG",
                     "TOTAL_SNOW", "TOTAL_SNOW_FLAG",
                     "TOTAL_PRECIPITATION", "MEAN_TEMPERATURE", sep = ",")
))

# Checks: one row per station-year, and the count matches the API
stopifnot(!anyDuplicated(xmas[c("CLIMATE_IDENTIFIER", "LOCAL_YEAR")]))
write_csv(xmas, file.path(raw_dir, "xmas_daily_bc.csv"))

# ---- 1b. One week earlier: 18 December ----------------------------------------
# Snow on the ground a week before Christmas, used as a "test" for a white
# Christmas (sensitivity, specificity, and predictive values in 05_).
dec18 <- fetch_all("climate-daily", list(
  PROVINCE_CODE = "BC", LOCAL_MONTH = 12, LOCAL_DAY = 18,
  sortby = "CLIMATE_IDENTIFIER,LOCAL_YEAR",
  properties = paste("CLIMATE_IDENTIFIER", "STATION_NAME", "LOCAL_YEAR",
                     "SNOW_ON_GROUND", "SNOW_ON_GROUND_FLAG", sep = ",")
))
stopifnot(!anyDuplicated(dec18[c("CLIMATE_IDENTIFIER", "LOCAL_YEAR")]))
write_csv(dec18, file.path(raw_dir, "dec18_daily_bc.csv"))

# ---- 2. Station list ----------------------------------------------------------
# Elevation (m) and coordinates are used to join records from stations that
# moved or changed ID (02_join_stations.R) and for the elevation analysis.
stations <- fetch_all("climate-stations", list(
  PROV_STATE_TERR_CODE = "BC",
  sortby = "STN_ID",
  properties = paste("STN_ID", "CLIMATE_IDENTIFIER", "STATION_NAME",
                     "ELEVATION", "FIRST_DATE", "LAST_DATE",
                     "DLY_FIRST_DATE", "DLY_LAST_DATE", sep = ",")
)) |>
  mutate(ELEVATION = as.numeric(ELEVATION))

stopifnot(!anyDuplicated(stations$CLIMATE_IDENTIFIER))
write_csv(stations, file.path(raw_dir, "stations_bc.csv"))

# ---- Summary --------------------------------------------------------------------
n_obs <- sum(!is.na(xmas$SNOW_ON_GROUND))
message(
  "Saved ", nrow(xmas), " station-years (", n_obs, " with a snow depth) from ",
  n_distinct(xmas$CLIMATE_IDENTIFIER), " stations, and ",
  nrow(stations), " stations in the station list."
)
