# presence.csv — columns and interpretation

This document explains the columns, computed values and interpretation of the CSV produced by `presence.r` (example file: `data/csv/grenoble/presence.csv`). Use this as a reference to read and interpret the output.

## Overview
- `time`: Temporal aggregation flag — `aggregate` = 24‑hour aggregated; `individual` = per‑hour rows (see `start`/`end`).
- `space`: Spatial aggregation flag — `aggregate` = whole territory; `individual` = per spatial unit (`code`).
- `code`: Spatial unit identifier (sector / partition code used in the analysis).
- `name`: Human name for the `code` (from the shapefile `sf$name` or falls back to the area/argument name).
- `start`, `end`: Hour interval encoded as integers. For `time == individual` these are hourly bins: the script uses `start` values in the range 4:28 and sets `end = start + 1` (so `start=8,end=9` means 08:00–09:00). For `time == aggregate` these are set to 0 (NA changed to 0 in the final output).

## Sources
- `traj_df` / `deplatraj_df`: the trip-based source. This table is built from trips and uses the field `T3` mapped to transport modes (`car`, `walk`, `pts`, `bike`, `other`). Presence computed from this source is tagged `status = 'modes'` when `indicator == 'presence'`.
- `depla_df` / `deplaexpanded_df`: the deplacement/activity source. This table is built from activity/deplacement records and uses the field `D5` mapped to activity categories. Presence computed from this source is tagged `status = 'activity'` when `indicator == 'presence'`.
- These two sources are separate in the script: the same row is not expected to contain both mode and activity information. Instead, the script keeps both perspectives in the output CSV.

## Key fields and how they are computed
- `indicator`: Type of row. Possible values:
  - `presence` — raw presence totals (calculated from deplacements or trajets).
  - `modes` — breakdown by transport mode (rows where `status` is the mode name).
  - `activity` — breakdown by activity (rows where `status` is the activity label).
  - `fluctuation` — difference between presence and resident population.
  - `attractiveness` — normalized attractiveness score.
- `status`: Meaning depends on `indicator`:
  - For `modes`: the mode (e.g. `car`, `walk`, `pts`, `bike`, `other`).
  - For `activity`: activity label mapped from the activity reference table.
  - For `presence`: set to `'modes'` or `'activity'` depending on the source table used to compute presence. That row is then the total presence across all modes or all activities, not a breakdown by individual mode/activity. When not applicable it's `'none'`.
- `total`: Weighted count of people (weights from the survey weight variable `coem` in the script). Interpretation depends on context:
  - For disaggregated `presence` rows: `total = moving + not_mov` (moving people + those who reported staying at home) — estimated people present in the sector/time.
  - For territory‑aggregate rows (`aggregate_space = TRUE`) the code uses `total = moving` (note: aggregate vs disaggregate differ here).
  - For `modes`/`activity`: the estimated number of people using that mode / doing that activity in the same `code`/`time`.
  - For `fluctuation`: `total = pres - pop` (presence minus resident population).
- `value`: Normalised metric whose meaning depends on `indicator`:
  - `presence`: `value = total / sum(pop_df$pop)` — fraction of the entire territory population present in that sector/time.
  - `modes`/`activity`: `value = total / pres` — share of present people in that sector/time using that mode or doing that activity.
  - `fluctuation`: `value = (pres - pop) / pop` — proportional fluctuation relative to residents (positive → net influx).
  - `attractiveness`: `value = (moving/pop) * (total_res/total_mov)` where `total_res = sum(pop_df$pop)` and `total_mov = sum(presence$moving)`. This normalizes movers-per-capita by the territory average, so values > 1 indicate stronger-than-expected attraction.
- `density`: Presence density (people per sq.km), computed when the shapefile contains `sqkm`: `density = total / sqkm`.
- `total_multi`: Fractional count added when respondents are split across multiple activities/statuses in the same grouping; the code distributes fractional weights to avoid double counting.
- `value_multi`: `total_multi / total` — share of `total` attributable to fractional/multi‑activity attribution.
- `partition`: Territorial partition name used for that block (for example `none` or a partition passed in the script arguments).
- `class`: Present only when the script is run with class segmentation (`args$class = TRUE`) — socio‑demographic class label.

## Important interpretation notes
- All `total` counts are survey‑weighted (the script uses `coem`). Treat `total` as estimated persons, not raw respondent counts.
- Time bins use the script's encoding: `start` values in 4:28 with `end = start + 1`. The final script filters rows where `start <= 29 & end <= 30`, so buckets may include early/late sentinel bins.
- Aggregation inconsistency: when `aggregate_space = TRUE` the territory-level `presence$total` uses `moving` only, while the per-sector case adds `not_mov` (moving + not_mov). This makes direct comparisons between aggregated and disaggregated `total` values non‑trivial — beware when summing/contrasting.
- `value` is context dependent — check the `indicator` first. It can represent a fraction of territory population, a share of local presence, a ratio against residents, or a normalized attractiveness score.
- To obtain the resident population of a `code`, consult the input population table (`population_df` / `pop_df`) used by the script — it contains `pop`, `mov`, `not_mov` for each `code`.

## Quick example
- Row: `time=individual`, `space=individual`, `code=123`, `start=8`, `end=9`, `indicator=modes`, `status=car`, `total=50`, `value=0.25`  
  → In sector `123` between 08:00–09:00 an estimated 50 people (weighted) used cars; those 50 represent 25% of all people present in that sector/hour.

## Suggested quick R checks
You can inspect the CSV and sanity check common views with dplyr. Example commands:

```r
library(readr); library(dplyr)
pres <- read_csv('data/csv/grenoble/presence.csv')
# Top attractors (aggregate time, individual space)
pres %>% filter(indicator=='attractiveness', time=='aggregate', space=='individual') %>% arrange(desc(value)) %>% head(20)

# Mode share during morning peak (08:00-09:00)
pres %>% filter(indicator=='modes', start==8, end==9, space=='individual') %>% arrange(desc(value))

# Fluctuation example
pres %>% filter(indicator=='fluctuation') %>% arrange(desc(value)) %>% head(20)
```


