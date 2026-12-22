# Modeling decisions

This document records package-wide choices that affect the interpretation of
derived data and indicators. YAML settings describe a survey's files and
schema; they do not change these modeling rules unless stated below.

## Time and trip inclusion

- The modeled survey day is 04:00–28:00: a 24-hour period expressed as minutes
  after midnight. Hourly intervals start at hours 4 through 27; 28:00 is the
  exclusive end boundary.
- A trip is retained when it is chronologically valid and overlaps this
  period. A trip crossing either boundary remains in cleaned trip data with
  its recorded times. Sequence and hourly derivations clip it to the day.
- Minute-based sequences preserve the clipped partial duration. Hourly trip
  data assigns a trip to every hour bin it touches, and each bin represents a
  full hour. For example, 03:30–04:30 is clipped to 04:00–04:30 in a sequence
  and contributes to the 04:00–05:00 hourly bin.
- Trip times are rounded to the nearest five minutes during cleaning (minute
  remainders below 3 round down; remainders of 3 or more round up).

## Spatial scope and population

- A trip belongs to the study territory only when both its origin and
  destination map to the configured spatial reference.
- Population estimates use household expansion weights and distinguish
  movers from stationary people. Missing moving-state codes are treated as
  stationary; codes above 2 are excluded from person records.
- Presence includes stationary people as well as movers. Weighted counts use
  the household expansion weight.
- Polygon areas are calculated in a projected CRS, defaulting to EPSG:2154
  (Lambert-93). Configure `area_crs` for another territory. GeoJSON exports
  use WGS 84 longitude/latitude (CRS84).

## Trips and legs

- The general category sequence preserves transport modes at the leg level.
  Trips without an associated leg are treated as walking. A separate
  alternating activity and trip-mode sequence follows Kamilla's approach:
  each trip uses the mode of its last leg and retains its leg count. This
  provides one event per trip for time-budget summaries while preserving the
  detailed leg-level records for other analyses.

## Sequence classification

- Activity-sequence dissimilarities use TraMineR's DHD method, followed by
  hierarchical clustering with Ward's method. The pipeline currently
  classifies activity sequences; transport-mode sequences can be prepared by
  the lower-level sequence functions.
- Sequence class profiles use household expansion weights. Optional sampling
  for classification is controlled by the pipeline's `sample_percentage` and
  `seed` arguments.
