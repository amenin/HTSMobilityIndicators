
# Survey-day bounds are expressed as minutes after midnight. The interval
# from 04:00 to 28:00 is exactly 1,440 minutes long.
SURVEY_DAY_START_HOUR <- 4L
SURVEY_DAY_END_HOUR <- 28L
SURVEY_DAY_START_MINUTES <- SURVEY_DAY_START_HOUR * 60L
SURVEY_DAY_END_MINUTES <- SURVEY_DAY_END_HOUR * 60L

#' Estimate population by spatial partition
#'
#' Estimates the survey-represented population for each spatial sector,
#' using household expansion weights. Population estimates are separated
#' into movers and stationary persons.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves one population dataset per configured spatial partition
#'   in the intermediate data directory.
#' @export
estimatePopulationBySpatialPartition <- function(config) {
    persons_df <- getIntermediateFile(config, "persons.rds")

    if (is.null(persons_df)) {
        stop("Required intermediate data is missing. Run the preceding preparation steps with run_pipeline() first.")
    }

    space_ref <- getSpatialReference(config)

    partitions <- getSpatialPartitions(config)
    for (partition in partitions) {
        result_df <- persons_df %>% 
            mutate(sector = toSpatialPartition(residential_zone, partition, space_ref)) %>%
            group_by(sector, moving_state) %>%
            summarise(
                total = sum(household_weight),
                .groups = "drop"
            ) %>%
            # Convert from long format (one row per status) to wide format (columns for each status)
            spread(moving_state, total) %>%
            mutate(population = moving + stationary)

        file_name <- paste0(partition,'_population')
        saveIntermediateFile(result_df, config, file_name)
    }
}

#' Complete trips with initial and final activity records
#'
#' Adds activity records at both ends of each person's observed trip day.
#' The initial record spans 04:00 to the first departure, and the final
#' record spans the last arrival to 28:00. Their locations and mapped
#' activities come from the first trip's origin purpose and the last trip's
#' destination purpose, respectively.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves `trips_with_home_activity.rds` in the intermediate
#'   data directory. Does not return a data frame.
#'
#' @seealso [expandActivitiesToHourlyIntervals()],
#'   [deriveActivityModeSequences()]
#' @export 
completeTripsWithHomeActivities <- function(config) {
    trips_df <- getIntermediateFile(config, "trips.rds")

    if (is.null(trips_df)) {
        stop("Required intermediate data is missing. Run the preceding preparation steps with run_pipeline() first.")
    }

    message("Adding initial and final activity records...")
 
    trips_expanded <- trips_df %>%
        group_by(pcode) %>%
        group_modify(~ {
            first_trip <- dplyr::slice_head(.x, n = 1)
            last_trip <- dplyr::slice_tail(.x, n = 1)

            initial_home <- first_trip %>%
            mutate(across(everything(), ~ .x[NA_integer_])) %>%
            mutate(
                pulling_zone = first_trip$pulling_zone[[1]],
                trip_nb = first_trip$trip_nb[[1]],
                destination = first_trip$origin[[1]],
                activity = first_trip$activity_before[[1]],
                depart_hour = 4,
                depart_min = 0,
                arrival_hour = first_trip$depart_hour[[1]],
                arrival_min = first_trip$depart_min[[1]],
                household_weight = first_trip$household_weight[[1]]
            )

            final_home <- last_trip %>%
                mutate(across(everything(), ~ .x[NA_integer_])) %>%
                mutate(
                    pulling_zone = last_trip$pulling_zone[[1]],
                    trip_nb = last_trip$trip_nb[[1]],
                    destination = last_trip$destination[[1]],
                    activity = last_trip$activity[[1]],
                    depart_hour = last_trip$arrival_hour[[1]],
                    depart_min = last_trip$arrival_min[[1]],
                    arrival_hour = SURVEY_DAY_END_HOUR,
                    arrival_min = 0,
                    household_weight = last_trip$household_weight[[1]]
                )

            bind_rows(initial_home, .x, final_home)
        }) %>%
        ungroup()

    saveIntermediateFile(trips_expanded, config, "trips_with_home_activity")
}

#' Expand activities into hourly intervals
#'
#' Splits activity intervals into hourly records. Stays before and after the
#' first and last trip use the activity records created by
#' [completeTripsWithHomeActivities()]; stays between trips run from arrival
#' to the next departure. Any hour touched by a stay is represented by its
#' full hourly bin. The survey-day interval is clipped to hours 4 through 28.
#'
#' Maps activity destinations to each configured spatial partition.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves one hourly activity dataset per configured spatial
#'   partition in the intermediate data directory.
#'
#' @seealso [completeTripsWithHomeActivities()]
#' @export
expandActivitiesToHourlyIntervals <- function(config){

    trips_expanded_df <- getIntermediateFile(config, "trips_with_home_activity.rds")

    if (is.null(trips_expanded_df)) {
        stop("Required intermediate data is missing. Run the preceding preparation steps with run_pipeline() first.")
    }

    temp_df <- deriveStayIntervals(trips_expanded_df) %>%
        mutate(
            interval_id = row_number(),
            start_hour = floor(start / 60),
            end_hour = ceiling(end / 60),
            times = end_hour - start_hour
        ) %>%
        filter(times > 0)
    
    # replicate each row according to how many hours the stay lasted
    temp_df <- temp_df[rep(seq_len(nrow(temp_df)), temp_df$times),]
    
    temp_df <- temp_df %>%
        group_by(interval_id) %>%
        mutate(start = start_hour + row_number() - 1, end = start + 1) %>%
        ungroup() %>%
        select(pcode, destination, start, end, household_weight, activity)

    space_ref <- getSpatialReference(config)
    partitions <- getSpatialPartitions(config)
    for (partition in partitions) {
        data_df <- temp_df %>%
            mutate(destination = toSpatialPartition(destination, partition, space_ref))
        
        saveIntermediateFile(data_df, config, paste0(partition, '_hourly_activity_intervals'))
    }
}

#' Prepare trips as hourly intervals
#'
#' Assigns trips to hourly intervals based on their departure and arrival hour
#' and maps their destinations to each configured spatial partition. Trips
#' crossing either time boundary are clipped to hours 4 through 28. Any hour
#' touched by a trip is represented by its full hourly bin in these datasets.
#' When `flows` is `TRUE`, also maps and retains origin sectors
#' to support origin-destination flow analysis.
#'
#' @param config Project configuration loaded from a YAML file.
#' @param flows Logical. If `TRUE`, preserves origin and destination
#'   sectors and trip identifiers for OD flow calculations.
#'   Defaults to `FALSE`.
#'
#' @return Saves one dataset per configured spatial partition:
#'   `hourly_trip_intervals` when `flows = FALSE`, or
#'   `hourly_od_flows` when `flows = TRUE`.
#' @export 
expandTripsToHourlyIntervals <- function(config, flows = FALSE) {
    trips_legs_df <- getIntermediateFile(config, "trips_with_legs.rds")

    if (is.null(trips_legs_df)) {
        stop("Required intermediate data is missing. Run the preceding preparation steps with run_pipeline() first.")
    }

    temp_df <- trips_legs_df %>%
        group_by(pcode) %>%
        mutate(
            start = pmax(
                SURVEY_DAY_START_HOUR,
                pmin(depart_hour, SURVEY_DAY_END_HOUR)
            ),
            end = pmax(
                SURVEY_DAY_START_HOUR,
                pmin(arrival_hour, SURVEY_DAY_END_HOUR)
            ),
            dura = end - start,
            times = pmax(1, trunc(dura))
        ) %>%
        arrange(origin, start, end)
    
    # replicate the rows according to each displacement duration
    temp_df <- temp_df[rep(seq_len(nrow(temp_df)), temp_df$times),]
    
    temp_df <- temp_df %>%
        group_by_at(group_vars(trajet = TRUE, flows = flows)) %>%
        mutate(index = row_number()) %>%
        ungroup() %>%
        mutate(
            start = ifelse(dura > 1, start + index - 1, start),
            end = pmin(start + 1, SURVEY_DAY_END_HOUR)
        ) %>%
        select(select_vars(trajet = TRUE, flows = flows)) 

    space_ref <- getSpatialReference(config)
    partitions <- getSpatialPartitions(config)
    for (partition in partitions) {
        data_df <- temp_df %>%
            mutate(destination = toSpatialPartition(destination, partition, space_ref))

        if (flows) {
            data_df <- data_df %>%
                mutate(origin = toSpatialPartition(origin, partition, space_ref))
        }
        
        file_name <- if (flows) "hourly_od_flows" else "hourly_trip_intervals"
        file_name <- paste0(partition, "_", file_name) # Add partition to the name 

        saveIntermediateFile(data_df, config, file_name)
    }
}

#' Derive activity sequences
#'
#' Converts trip records into activity sequences, representing each
#' person's successive stays by their spatial location, activity
#' and start and end times expressed as minutes after midnight,
#' bounded to the 04:00-28:00 survey day.
#'
#' The 04:00-28:00 bounds are 240 and 1,680 minutes after midnight. An
#' activity or trip interval crossing either boundary is clipped to that
#' boundary in the sequence output.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return A data frame containing person identifiers, locations,
#'   activity labels and temporal boundaries.
#' @export 
deriveActivitySequences <- function(config) {
    trips_with_home_activity_df <- getIntermediateFile(config, "trips_with_home_activity.rds")

    if (is.null(trips_with_home_activity_df)) {
        stop("Required intermediate data is missing. Run the preceding preparation steps with run_pipeline() first.")
    }

    print(head(trips_with_home_activity_df, 10))

    deriveStayIntervals(trips_with_home_activity_df) %>%
        transmute(
            pcode,
            space = as.character(destination),
            start,
            end,
            activity = as.character(activity)
        )

}

#' Derive transport-mode sequences
#'
#' Converts trip and transport-leg records into transport-mode
#' sequences, with start and end times expressed as minutes after midnight
#' and bounded to the 04:00-28:00 survey day.
#'
#' Boundary-crossing trips are retained and clipped to 240-1,680 minutes.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return A data frame containing person identifiers, transport
#'   modes and temporal boundaries.
#' @export
deriveTransportModeSequences <- function(config) {
    trips_with_legs_df <- getIntermediateFile(config, "trips_with_legs.rds")

    if (is.null(trips_with_legs_df)) {
        stop("Required intermediate data is missing. Run the preceding preparation steps with run_pipeline() first.")
    }

    trips_with_legs_df %>% 
        mutate(
            start = convertToMinutes(depart_hour, depart_min),
            end = convertToMinutes(arrival_hour, arrival_min)
        ) %>%
        select(pcode, start, end, transport_mode)
}

#' Derive combined activity and transport-mode sequences
#'
#' Combines activity and transport-mode sequences into a unified
#' chronological representation of each person's stays and movements.
#' Missing activity and transport-mode values are replaced with
#' corresponding stay and movement labels.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves `category_sequences.rds` in the intermediate
#'   data directory.
#' @export 
deriveCategoriesSequences <- function(config) {
    activity_sequences <- deriveActivitySequences(config)
    transport_mode_sequences <- deriveTransportModeSequences(config)

    sequences_df <- bind_rows(activity_sequences, transport_mode_sequences) %>%
        arrange(pcode, start, end) %>%
        mutate(
            transport_mode = replace_na(transport_mode, "stay"),
            activity = replace_na(activity, "moving"),
            space = replace_na(as.character(space), "*")
        ) 
    
    saveIntermediateFile(sequences_df, config, "category_sequences")
}

#' Derive ordered activity and trip-mode sequences
#'
#' Creates one chronological event table per person, alternating activity
#' intervals and trip intervals. Each trip is represented by the mapped mode
#' of its last leg, matching the trip-level mode choice in Kamilla's analysis.
#' The number of associated legs is retained as `leg_count`. Trips without
#' associated legs use the walking mode assigned during cleaning and have a
#' leg count of zero.
#'
#' This output is separate from `category_sequences`, which continues to
#' preserve each transport leg. Trip intervals use the trip's recorded
#' departure and arrival times, clipped to the survey-day bounds; leg-specific
#' times are not available in the current input schema.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves `activity_mode_sequences.rds` in the intermediate data
#'   directory. Each row has an event type, sequence order, start and end
#'   times in minutes after midnight, duration, and the applicable activity or
#'   transport mode. Trip rows also retain trip identifiers, endpoints, and
#'   leg counts.
#' @export
deriveActivityModeSequences <- function(config) {

    activity_sequences <- deriveActivitySequences(config) %>% 
        mutate(sequence_type = "activity")

    trips_with_legs_df <- getIntermediateFile(config, "trips_with_legs.rds")
    if (is.null(trips_with_legs_df)) {
        stop("Required intermediate data is missing. Run the preceding preparation steps with run_pipeline() first.")
    }

    trip_sequences <- trips_with_legs_df %>%
        group_by(pcode, trip_nb) %>%
        arrange(leg_nb, .by_group = TRUE) %>%
        summarise(
            start = first(convertToMinutes(depart_hour, depart_min)),
            end = first(convertToMinutes(arrival_hour, arrival_min)),
            transport_mode = as.character(dplyr::last(transport_mode)),
            origin = as.character(first(origin)),
            destination = as.character(first(destination)),
            leg_count = sum(!is.na(leg_nb)),
            .groups = "drop"
        ) %>%
        ungroup() %>%
        mutate(sequence_type = "transport_mode")

    sequences_df <- bind_rows(activity_sequences, trip_sequences) %>%
        filter(!(sequence_type == "activity" &
            start == SURVEY_DAY_START_MINUTES & end == SURVEY_DAY_START_MINUTES)) %>%
        arrange(pcode, start, end, sequence_type) %>%
        group_by(pcode) %>%
        mutate(
            sequence_order = row_number(),
            duration = end - start
        ) %>%
        ungroup() %>%
        select(
            pcode, sequence_order, sequence_type, start, end, duration,
            activity, transport_mode, space, trip_nb, origin, destination,
            leg_count
        )

    saveIntermediateFile(sequences_df, config, "activity_mode_sequences")
}


# ----------------------------------------
# Helper functions

#' Convert hours and minutes to minutes
#'
#' Converts hour and minute values into minutes after midnight and bounds
#' them to the configured minimum and maximum times. By default, these are
#' 04:00 and 28:00, defining a 24-hour survey day.
#'
#' @param hour Numeric vector of hours.
#' @param minute Numeric vector of minutes.
#' @param max_time Maximum allowed time in minutes. Defaults to 1680
#'   (28:00).
#' @param min_time Minimum allowed time in minutes. Defaults to 240
#'   (04:00).
#'
#' @return Numeric vector of times expressed in minutes.
#' @keywords internal
convertToMinutes <- function(
    hour,
    minute,
    max_time = SURVEY_DAY_END_MINUTES,
    min_time = SURVEY_DAY_START_MINUTES
) {
    pmax(min_time, pmin(hour * 60 + minute, max_time))
}

#' Derive activity stays from boundary and trip records
#'
#' Builds activity intervals from the initial and final activity records and
#' from each trip's destination arrival until the next trip's departure.
#' Times are clipped to the survey-day bounds.
#'
#' @param trips_with_home_activity_df Trip data completed with boundary
#'   activity records by [completeTripsWithHomeActivities()].
#'
#' @return A data frame with person, activity, destination, minute-based
#'   start and end, and household expansion weight.
#' @keywords internal
deriveStayIntervals <- function(trips_with_home_activity_df) {
    boundary_stays <- trips_with_home_activity_df %>%
        filter(is.na(origin)) %>%
        transmute(
            pcode,
            activity,
            destination,
            start = convertToMinutes(depart_hour, depart_min),
            end = convertToMinutes(arrival_hour, arrival_min),
            household_weight
        )

    between_trip_stays <- trips_with_home_activity_df %>%
        filter(!is.na(origin)) %>%
        group_by(pcode) %>%
        arrange(trip_nb, .by_group = TRUE) %>%
        mutate(
            start = convertToMinutes(arrival_hour, arrival_min),
            end = dplyr::lead(convertToMinutes(depart_hour, depart_min))
        ) %>%
        ungroup() %>%
        filter(!is.na(end)) %>%
        transmute(
            pcode,
            activity,
            destination,
            start,
            end,
            household_weight
        )

    bind_rows(boundary_stays, between_trip_stays) %>%
        filter(start <= end)
}

#' Define grouping variables for interval processing
#'
#' Builds the grouping variable names used when expanding trip
#' records into hourly intervals.
#'
#' @param trajet Logical. If `TRUE`, includes the trip identifier.
#'   Defaults to `FALSE`.
#' @param flows Logical. If `TRUE`, groups by both origin and
#'   destination; otherwise, groups by destination only.
#'   Defaults to `FALSE`.
#'
#' @return Character vector of grouping variable names.
#' @keywords internal
group_vars <- function(trajet = FALSE, flows = FALSE) {
  vars <- c('pcode')
  vars <- if (flows) c(vars, 'origin', 'destination') else c(vars, 'destination')
  vars <- c(vars, 'start', 'end', 'dura')
  vars <- if (trajet) c(vars, 'trip_nb') else vars
}

#' Define variables to retain in expanded interval datasets
#'
#' Selects the columns to retain when preparing hourly interval
#' datasets, depending on whether trip and OD flow information
#' is required.
#'
#' @param trajet Logical. If `TRUE`, includes transport mode and
#'   activity information. Defaults to `FALSE`.
#' @param flows Logical. If `TRUE`, includes origin, destination
#'   and trip identifiers. Defaults to `FALSE`.
#'
#' @return Character vector of column names.
#' @keywords internal
select_vars <- function(trajet = FALSE, flows = FALSE){
  vars <- c('pcode')
  vars <- if (flows) c(vars, 'origin', 'destination', 'trip_nb') else c(vars, 'destination')
  vars <- c(vars, 'start', 'end', 'household_weight')
  if (trajet) c(vars, 'transport_mode', 'activity') else c(vars, 'activity')
}

#' Map spatial codes to a target territorial partition
#'
#' Replaces pulling-sector codes from the spatial reference
#' with their corresponding codes in the requested territorial
#' partition.
#'
#' @param x Vector of source spatial codes.
#' @param target Name of the target spatial partition column
#'   in the reference table.
#' @param space_ref Spatial reference table containing source
#'   and target partition codes.
#'
#' @return Vector of spatial codes corresponding to the target partition.
#' @keywords internal
toSpatialPartition <- function(x, target, space_ref) {
  plyr::mapvalues(
    as.character(x),
    from = as.character(space_ref$residential_zones),
    to = as.character(space_ref[[target]]),
    warn_missing = FALSE
  )
}

#' Generate derived datasets for indicator calculation
#'
#' Runs the processing steps required to prepare derived datasets:
#' \itemize{
#'   \item Estimates population by spatial partition.
#'   \item Adds initial home-activity records.
#'   \item Expands activities into hourly intervals.
#'   \item Prepares hourly trip intervals and OD flows.
#'   \item Derives combined activity and transport-mode sequences.
#' }
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves the derived datasets in the intermediate data directory.
#' @export 
prepareDerivedDatasets <- function(config) {
    estimatePopulationBySpatialPartition(config)

    completeTripsWithHomeActivities(config)
    expandActivitiesToHourlyIntervals(config)
    expandTripsToHourlyIntervals(config)
    expandTripsToHourlyIntervals(config, flows = TRUE)

    deriveCategoriesSequences(config)
    deriveActivityModeSequences(config)
}


