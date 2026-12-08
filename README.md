# Will it be a white Christmas?

Odds of snow on Christmas morning in BC, 1955 to 2025. An analysis of Environment and Climate Change Canada daily climate records for every BC weather station: the share of white Christmases at 211 places, with confidence intervals, how the odds have changed by decade, and how they relate to El Niño and La Niña, elevation, and snow a week before.

**Live site:** https://emmabranch.github.io/bc-white-christmas/ · **More projects:** [github.com/emmabranch](https://github.com/emmabranch)

![Christmas tree motif](images/motif.svg)

> This is a personal project. It is not affiliated with or endorsed by Environment and Climate Change Canada. The numbers describe past Christmases at each station and are not a forecast.

## What it does

- Downloads snow on the ground for 25 December (and 18 December) at every BC station from the ECCC MSC GeoMet API, 1955 to 2025.
- Joins nearby stations (within 10 km and 100 m of elevation) into long records for each place, and keeps places with at least 20 observed Christmases.
- Uses ECCC's definition of a white Christmas (at least 2 cm of snow on the ground), and estimates each place's share with a Wilson 95% confidence interval.
- Estimates the change by decade and between 1961 to 1990 and 1991 to 2025 as rate ratios, using Poisson models with place fixed effects and cluster-robust standard errors.
- Runs sensitivity analyses: a 1 cm threshold, a balanced panel of long-running stations, and anchor stations only.
- Compares El Niño, La Niña, and neutral years (NOAA Oceanic Niño Index), elevation bands, and "perfect" Christmases (white with fresh snow).
- Treats snow on 18 December as a screening test for a white Christmas (sensitivity, specificity, and predictive values, with cluster-bootstrap intervals).
- Publishes a Quarto site with a "look up your town" map and charts in the project's colours.

## Data and licences

| Source | Use | Licence or terms |
|---|---|---|
| Environment and Climate Change Canada, daily climate data and climate stations (MSC GeoMet API) | Snow on the ground, new snow, station locations and elevations | ECCC Data Servers End-use Licence. Redistribution allowed with attribution: "Contains information licenced under the Data Server End-use Licence of Environment and Climate Change Canada." |
| NOAA Climate Prediction Center, Oceanic Niño Index | El Niño and La Niña phase | US government work, public domain |

Missing years (no snow depth recorded on 25 December) are left out, not counted as snowless. Every share shows how many years it rests on.

- **Code:** MIT licence (see [`LICENSE`](LICENSE)).
- **Text, charts, and the cleaned tables in `data/`:** CC BY 4.0, credit Emma Branch. The underlying observations belong to Environment and Climate Change Canada and carry the attribution above.

## How to reproduce

Requires R (4.3 or later) with dplyr, tidyr, purrr, readr, stringr, httr2, jsonlite, ggplot2, ragg, systemfonts, scales, plotly, leaflet, DT, and htmltools, and Quarto.

In Terminal, from the project folder:

```bash
Rscript R/01_download.R        # ECCC daily data for 25 and 18 December, and station metadata (about 2 minutes)
Rscript R/02_join_stations.R   # joins nearby stations into place records
Rscript R/03_analysis.R        # shares, rate ratios, sensitivity analyses, ENSO, and elevation
Rscript R/04_banner.R          # hero stripes from the long-running stations
Rscript R/05_week_before.R     # snow a week before as a screening test
quarto render
```

Downloads go to `data-raw/` (excluded from Git). Cleaned records and results go to `data/`, which is kept in Git so the site can offer them as downloads.

## Limitations

- The numbers are past odds at each station, not a forecast.
- Station coverage changes a lot over time, and the early decades rest on a small, mostly low-elevation set of stations.
- Missing years may not be random, and there is no way to check this in the data.
- Joined records mix nearby stations, and a station is a point, not a whole town.
- The balanced panel of long-running stations shows a smaller drop that is not statistically significant.
- Elevation is confounded with distance from the ocean.

The full list is on the site's [Limitations](https://emmabranch.github.io/bc-white-christmas/limitations.html) page.

## About me

I'm Emma Branch, an epidemiologist and data analyst in British Columbia, and a PhD candidate in Population and Public Health at the University of British Columbia. I've spent about 10 years working with health research data, including registry analytics, REDCap database design, data governance, and performance measurement. I mostly work in R, SAS, and SQL, and build reports and tools with Quarto, Shiny, leaflet, and Power BI. Lately I've been applying the same habits to environmental and ocean data, mostly because I like maps and fish.

[More projects](https://github.com/emmabranch) · [LinkedIn](https://www.linkedin.com/in/embranch/) · emma.branch@gmail.com
