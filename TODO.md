# Integration with Kamilla's Grenoble 2020 work

This file is the handoff plan for resuming the integration. Work through the
open items in order and review each result before starting the next one.

## Where we are

- The package's existing pipeline and `testthat` suite are in place. The
  complete suite passed earlier (219 tests); after the sequence changes below,
  the focused derive and survey-day tests passed.
- Activity and transport-mode reference files now support multiple named
  classification columns. YAML selects the value column for each reference.
  Grenoble 2020 currently selects `group_7` activities and `group_5` modes.
- The 04:00–28:00 survey day and 1,440-minute cap are implemented. Chronologically
  valid trips that overlap the time window are retained, including trips that
  cross a time boundary. Their cleaned times remain intact; interval derivation
  clips them to the window. Geographic inclusion remains a separate rule:
  both trip endpoints must be in the configured territory.
- Reference-column validation and tests exist. Boundary, cleaning, spatial,
  and derive tests cover the existing pipeline behavior.
- A separate `activity_mode_sequences.rds` intermediate is now derived for
  time-budget work. It contains ordered activity and trip events. Each trip is
  represented by the mapped mode of its last leg, with `leg_count` retained.
  Trips without legs map to walking. Existing `category_sequences` continues
  to preserve leg-level modes.
- `completeTripsWithHomeActivities()` now adds initial and final activity
  records. It uses the first trip's origin activity/location and the last
  trip's destination activity/location, bounded by 04:00 and 28:00. It does
  not hard-code an activity label. Activity stays are derived from these
  records and from each trip arrival to the next departure; hourly expansion
  and activity sequences share this interval logic.
- The project-local renv library was updated with the current package after
  the command-line pipeline was found to be loading a stale installed copy.
  The saved Grenoble intermediate then completed `deriveCategoriesSequences()`
  successfully. In an open RStudio session, restart R before rerunning so an
  old namespace is not retained.
- `CONFIGURATION.md` is focused on YAML setup. `MODELING_DECISIONS.md` records
  package-wide rules and is linked from `README.md`.

## Decisions to preserve

- Reference CSVs hold one source code and several named mappings. YAML's
  `column` key selects the mapping for a run; no separate classification tag
  is needed.
- The general category sequence keeps one mapped mode per leg. The new
  activity-mode sequence follows Kamilla's trip-level representation by
  selecting the last leg's mode for each trip. This reduction is specific to
  that output; retain the detailed leg data for other analyses.
- A trip with no associated leg is treated as walking (source mode code 0,
  mapped through the reference file).
- Time-window overlap and territory inclusion are independent filters.
- Do not integrate Kamilla's Quarto report. Deliver indicator outputs as CSV
  or JSON through the package pipeline.

## Next steps

### 1. Validate the new alternating sequence against Kamilla's output

- Compare `activity_mode_sequences.rds` with Kamilla's `Tab_sequences.csv`
  for selected people, after aligning person identifiers, selected reference
  classes, and time units. Inspect the event order, activity durations, trip
  durations, locations, and final-leg mode selection.
- Cover a person with one trip, multiple trips, a multimodal trip, a trip with
  no legs, a zero-duration initial stay, and trips crossing 04:00 or 28:00.
- Confirm whether Kamilla's final stay should retain the last trip's mapped
  arrival activity and destination (current implementation) or be forced to a
  home category. Do not hard-code this without checking the source data.
- Check the duration invariant per person: valid event durations should total
  1,440 minutes. Decide how missing, invalid, overlapping, or negative
  intervals are reported; do not silently make them sum to 1,440.
- Review hourly activity interval output after the shared stay-interval
  change, especially partial-hour stays and zero-duration stays.

### 2. Integrate time-budget indicators

- Re-read the grouped budget calculations in Kamilla's R script (the section
  beginning “Creation de la Table des Budget-temps”) and compare with
  `kamilla-work/output/BT_2020.csv`.
- Implement a reusable grouped summary from `activity_mode_sequences`, rather
  than one block per category. Aggregate duration by person and category, then
  produce the required survey-level weighted summaries and outputs.
- Include categories absent for a person as zero budget. Keep missing or
  invalid durations distinguishable from a true zero. Report/validate the
  duration total against the 1,440-minute day.
- Decide with Aline which configured activity grouping(s) and mode grouping(s)
  should be used and which outputs are required (activity only, mode only,
  intermodality, or combinations). Current reference choices are activity
  `group_7` and mode `group_5` for Grenoble 2020.
- Add fixtures and tests for category absence, invalid duration, weighting,
  intermodal trips, no-leg walking, and total-duration validation. Add the
  indicator to the package pipeline and document its CSV/JSON schema.

### 3. Complete person enrichment and profile outputs

- Grenoble's `semantic_ref_2020.csv` currently has `mapped_value` only. If
  Kamilla's additional socio-demographic groupings are needed, add named
  classification columns and select the desired column in YAML using the
  already implemented `column` mechanism.
- Compare `variables_mapping.socio_demographics` and the semantic reference
  with the person variables used in `Ficpers.csv` and the analysis script.
  Identify missing variables and decide which are needed for indicators.
- Preserve the current population split into movers and stationary people.
  For movement-derived profiles, use people with trips as noted in
  `kamilla-work/notes.md`; confirm whether any person-level outputs also need
  non-movers.
- Test that chosen socio-demographic fields and weights survive enrichment and
  appear in the intended individual/profile outputs.

### 4. Verify Grenoble 2020 input equivalence

- The YAML points to four CSV exports under `data/input/grenoble_2020/`:
  household, person, displacement/trip, and transport-leg files. Kamilla's
  folder has curated Excel files (`Fichier_Menages.xlsx`,
  `Fichier_Personnes.xlsx`, `Fichier_Deplacements.xlsx`,
  `Fichier_Trajets.xlsx`). Their equivalence has not yet been confirmed.
- Compare record counts, variable names, IDs, key values, and any exclusions
  between each CSV and corresponding Excel file. Check whether Kamilla's
  script applies manual exclusions or data preparation not represented by the
  package. Record accepted differences and add validation/tests where useful.
- Investigate the parsing warnings previously emitted while loading the CSV
  inputs; capture `readr::problems()` for each file and decide which are
  expected versus data-quality issues.

### 5. Decide the role of dataset metadata

- The notes mention HTS name, perimeter, common space, and year, but their use
  is undecided. Identify which indicator output names, tables, or metadata
  fields actually need each value.
- Keep metadata out of the config unless it has a concrete downstream use;
  document the decision either way.

### 6. Final regression and documentation pass

- Run the full `testthat` suite after all integration work and verify the
  supported Grenoble 2010, Grenoble 2020, and Lyon 2015 configurations still
  validate. Do not claim full-suite success based only on focused tests.
- Regenerate roxygen documentation with `devtools::document()`; do not edit
  `man/` directly.
- Check CSV/JSON outputs against small expected fixtures and inspect the
  resulting schemas. Keep generated survey data and intermediate outputs out
  of source changes unless intentionally version-controlled.
- Update `README.md`, `CONFIGURATION.md`, and `MODELING_DECISIONS.md` only where
  the implemented behavior or user-facing choices changed.

## Useful files

- `kamilla-work/notes.md` — user's integration decisions and remaining
  questions.
- `kamilla-work/01_scriptR_Creer_Tables_Activites_et_Sequences_EMD2020.R` —
  activity/mode sequence construction, class recoding, and time-budget logic.
- `kamilla-work/output/Tab_sequences.csv` and `BT_2020.csv` — comparison
  outputs from Kamilla's work.
- `config/config_grenoble_2020.yaml` — current Grenoble 2020 input/reference
  mappings.
- `data/config/grenoble_2020/` — semantic, activity, and mode references.
- `R/data_processing_derive.R` — activity stays, hourly derivation, and both
  sequence representations.
- `R/indicators_main.R` and `R/indicators_sequences.R` — indicator pipeline
  and existing sequence classification.
- `tests/testthat/` — pipeline and reference tests.
