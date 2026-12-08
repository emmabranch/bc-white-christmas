# =============================================================================
# 04_banner.R
# Make the home page hero background: one stripe per Christmas, 1955 to 2025,
# coloured by the share of long-running stations (the balanced panel used in
# the sensitivity analysis) with a white Christmas that year. Snowless years
# are deep plum; the snowiest are icy blue and white.
#
# The balanced panel is used, not every station, because the same places
# report in every decade, so a stripe's colour reflects the weather rather
# than which stations happened to report.
#
# Input:  data/xmas_records.csv (made by R/02_join_stations.R)
# Output: figures/banner_stripes.png (a picture of the series; in Git so the
#         site can show it)
#         data/results_banner_years.csv (the numbers behind the stripes)
#
# Run from the project folder, in Terminal:  Rscript R/04_banner.R
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
})

records <- readr::read_csv("data/xmas_records.csv", show_col_types = FALSE,
                           col_types = readr::cols(record = "c", source_id = "c", .default = "?"))
dir.create("figures", showWarnings = FALSE)

# Balanced panel: the same rule as R/03_analysis.R (at least 5 observed
# Christmases in every decade from the 1960s to the 2010s)
balanced_ids <- records |>
  mutate(decade = 10 * (year %/% 10)) |>
  filter(between(decade, 1960, 2010)) |>
  count(record, decade) |>
  filter(n >= 5) |>
  count(record) |>
  filter(n == 6) |>
  pull(record)

by_year <- records |>
  filter(record %in% balanced_ids) |>
  summarise(n_places = n(), n_white = sum(depth_cm >= 2), .by = year) |>
  mutate(pct_white = 100 * n_white / n_places,
         n_panel = length(balanced_ids)) |>   # places in the panel (for the hero note)
  arrange(year)

readr::write_csv(by_year, "data/results_banner_years.csv")

# Colour on the share itself (0% to 100%), so a stripe means the same thing
# in every year: deep plum, project plum, light pink, icy blue, white.
banner <- ggplot(by_year, aes(x = year, y = 1, fill = pct_white)) +
  geom_tile(width = 1) +
  scale_fill_gradientn(colours = c("#3D0442", "#9B0FA0", "#F5B8FF", "#8FE3FF", "#FFFFFF"),
                       values = c(0, 0.3, 0.55, 0.8, 1), limits = c(0, 100), guide = "none") +
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0)) +
  theme_void()

ggsave("figures/banner_stripes.png", banner, width = 16, height = 6, dpi = 150)
message("Saved figures/banner_stripes.png (", nrow(by_year), " years, ",
        length(balanced_ids), " places; fewest ", min(by_year$n_places),
        " places in a year)")
