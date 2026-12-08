# =============================================================================
# site_numbers.R
# Numbers quoted in the text of several pages (home, Methods, Resources), read
# from the results files made by R/03_analysis.R, so the text updates whenever
# the analysis is re-run. Sourced at the top of each page.
# =============================================================================

suppressPackageStartupMessages(library(dplyr))

rd <- function(f, ...) readr::read_csv(file.path("data", f), show_col_types = FALSE, ...)
places  <- rd("results_places.csv", col_types = readr::cols(record = "c", .default = "?"))
periods <- rd("results_periods.csv")
decades <- rd("results_decades.csv", col_types = readr::cols(decade = "c", model = "c", .default = "d"))
enso    <- rd("results_enso.csv")
enso_raw <- rd("results_enso_raw.csv")
elev    <- rd("results_elevation.csv")
recs    <- rd("xmas_records.csv", col_types = readr::cols(record = "c", source_id = "c", .default = "?"))
rsum    <- rd("record_summary.csv", col_types = readr::cols(record = "c", .default = "?"))
agree   <- rd("join_agreement.csv", col_types = readr::cols(.default = "?", record = "c", id_a = "c", id_b = "c"))
stn     <- rd("record_stations.csv", col_types = readr::cols(record = "c", id = "c", .default = "?"))

# Formatting helpers
f0 <- function(x) formatC(x, format = "f", digits = 0, big.mark = ",")
f2 <- function(x) formatC(x, format = "f", digits = 2)
ci <- function(d) paste0(f2(d$rr), " (95% CI ", f2(d$lcl), " to ", f2(d$ucl), ")")
pct_ci <- function(d) paste0(f0(d$pct), "% (95% CI ", f0(d$lcl), "% to ", f0(d$ucl), "%)")

# Headline numbers
n_places   <- nrow(places)
n_xmas     <- nrow(recs)
n_stations <- nrow(stn)
n_joined   <- sum(rsum$analyzed & rsum$n_stations > 1)
agree_pct  <- 100 * sum(agree$agree) / sum(agree$n_years)
agree_n    <- sum(agree$n_years)

main <- filter(periods, model == "Main: 2 cm, all places")
cm1  <- filter(periods, model == "Sensitivity: 1 cm threshold")
bal  <- filter(periods, model == "Sensitivity: balanced panel")
anc  <- filter(periods, model == "Sensitivity: anchor station only")
dec  <- function(x) filter(decades, model == "Main: 2 cm, all places", decade == x)
le   <- filter(enso, model == "Main: La Niña compared with El Niño")
raw  <- function(ph) filter(enso_raw, enso == ph)
pl   <- function(x) filter(places, place == x)
less_pct <- f0(100 * (1 - main$rr))
# The same, for use inside brackets: "(rate ratio 0.89; 95% CI 0.85 to 0.93)"
ci_in <- function(d) paste0(f2(d$rr), "; 95% CI ", f2(d$lcl), " to ", f2(d$ucl))
