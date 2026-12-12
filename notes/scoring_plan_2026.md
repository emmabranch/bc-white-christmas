# Scoring the odds against Christmas 2026: analysis plan

Written 11 December 2026, before the outcome is known. The odds being scored are frozen in `data/forecast_2026_frozen.csv` (made by `R/06_freeze_2026_odds.R`). Nothing in this plan is changed after 25 December 2026. Anything added later is labelled as exploratory.

## Question

How well did each place's published odds of a white Christmas (1955 to 2025 records) describe what happened on 25 December 2026?

## Forecasts

- **Main:** `p_main`, the share of observed Christmases that were white, 1955 to 2025, as published on the site.
- **Secondary:** `p_recent`, the same share for 1991 to 2025 only. This asks whether recent years alone would have done better.
- **Baseline:** `p_baseline`, one probability for every place (0.48, the pooled share of all observed place-Christmases that were white). It is used only for the Brier skill score.
- **Rule of thumb:** snow on the ground (2 cm or more) on 18 December 2026 predicts a white Christmas. This is the screening-test result shown on the site.

## Outcome

A white Christmas is 2 cm or more of snow on the ground on the morning of 25 December 2026. This is the same definition as the main analysis. Trace (T) counts as 0 cm and not white.

For each place, the outcome is read from `latest_station`, the station that supplied that place's most recent Christmas. If that station has no 25 December 2026 value, other stations already in the same record are used, with the closest one first. A place with no value from any of its stations is left out, not counted as snowless. Places are never matched to new stations.

## Data

- ECCC MSC GeoMet climate-daily, `SNOW_ON_GROUND` for 25 December 2026 (and 18 December 2026 for the rule of thumb).
- Download when the daily check reports READY (27 December 2026 to 15 January 2027), and again on 15 January 2027. The 15 January download is final. ECCC values for recent days can be revised, so the download date is reported.
- The 1955 to 2025 results on the site are not changed. Scoring runs in its own script (`R/07_score_2026.R`, to be written) and writes its own results files.

## Measures

1. **Observed against expected:** the number of places that were white, compared with the sum of `p_main` over the places scored. The interval is a Poisson-binomial interval, which assumes places are independent. It is too narrow, because weather is shared across a region (see Limitations).
2. **Brier score:** the mean of (p minus outcome) squared over the places scored, for `p_main`, `p_recent`, and `p_baseline`. Lower is better.
3. **Brier skill score:** 1 minus the Brier score for `p_main` divided by the Brier score for `p_baseline`. Above 0 means the place-by-place odds did better than one number for all of BC.
4. **Calibration:** places grouped by `p_main` (0 to 20%, over 20 to 40%, over 40 to 60%, over 60 to 80%, over 80 to 100%). For each group, the share that were white (Wilson 95% confidence interval) is compared with the group's mean `p_main`.
5. **Surprises:** places with `p_main` of 80% or more that were green, and places with 20% or less that were white, listed by name.
6. **Rule of thumb:** sensitivity, specificity, positive predictive value, and negative predictive value for snow on 18 December, for 2026 alone, set beside the 1955 to 2025 values.

## Limitations to state on the page

- One Christmas is one draw of the weather. A single storm or warm spell can make dozens of stations white or green at once, so one year says little about calibration. A good or bad score is not evidence that the odds are right or wrong.
- Outcomes at nearby stations are correlated, so the confidence intervals here, which treat places as independent, are too narrow.
- Only places with a reporting station in 2026 are scored (about half of the 211; 110 have a Christmas recorded since 2023). These are not a random sample of places.
- The odds are past frequencies, not forecasts made for 2026. They do not use the 2026 weather, ENSO state, or snow already on the ground.
- 2026 values are provisional ECCC data.
