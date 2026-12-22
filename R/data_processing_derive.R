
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

#' Add initial home-activity records
#'
#' Inserts an initial activity record for each person, representing
#' their presence at home before the first recorded trip. The record
#' starts at 04:00 and ends at the first trip's departure time.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves `trips_with_home_activity.rds` in the intermediate
#'   data directory. Does not return a data frame.
#'
#' @seealso [expandActivitiesToHourlyIntervals()]
#' @export 
addInitialHomeActivities <- function(config) {
    trips_df <- getIntermediateFile(config, "trips.rds")

    if (is.null(trips_df)) {
        stop("Required intermediate data is missing. Run the preceding preparation steps with run_pipeline() first.")
    }

    message("Adding initial home activity records...")
 
    trips_expanded <- trips_df %>%
        group_by(pcode) %>%
        group_modify(~ {
            first_trip <- dplyr::slice_head(.x, n = 1)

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

            bind_rows(initial_home, .x)
        }) %>%
        ungroup()

    saveIntermediateFile(trips_expanded, config, "trips_with_home_activity")
}

#' Expand activities into hourly intervals
#'
#' Splits activity intervals into hourly records based on the departure
#' hour of the current trip and the arrival hour of the next trip.
#' Uses hour 29 as the end boundary for the last activity of the day.
#'
#' Maps activity destinations to each configured spatial partition.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves one hourly activity dataset per configured spatial
#'   partition in the intermediate data directory.
#'
#' @seealso [addInitialHomeActivities()]
#' @export
expandActivitiesToHourlyIntervals <- function(config){

    trips_expanded_df <- getIntermediateFile(config, "trips_with_home_activity.rds")

    if (is.null(trips_expanded_df)) {
        stop("Required intermediate data is missing. Run the preceding preparation steps with run_pipeline() first.")
    }

    temp_df <- trips_expanded_df %>%
        group_by(pcode) %>%
        mutate(start = depart_hour, 
            end = ifelse(is.na(lead(arrival_hour)), 29, lead(arrival_hour)),
            dura = end - start, 
            times = ifelse(dura == 0, 1, dura))
    
    # replicate each row according to how many hours the stay lasted
    temp_df <- temp_df[rep(seq_len(nrow(temp_df)), temp_df$times),]
    
    temp_df <- temp_df %>%
        group_by_at(group_vars()) %>%
        mutate(index = row_number()) %>%
        ungroup() %>%
        mutate(start = ifelse(dura > 1, start + (index-1), start), 
            end = ifelse(dura > 1, start + 1, ifelse(dura == 0, end+1, end))) %>%
        select(select_vars()) 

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
#' and maps their destinations to each configured spatial partition.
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
        mutate(start = depart_hour, end = arrival_hour,
            dura = end - start, 
            times = ifelse(dura == 0, 1, trunc(dura))) %>%
        arrange(origin, start, end)
    
    # replicate the rows according to each displacement duration
    temp_df <- temp_df[rep(seq_len(nrow(temp_df)), temp_df$times),]
    
    temp_df <- temp_df %>%
        group_by_at(group_vars(trajet = TRUE, flows = flows)) %>%
        mutate(index = row_number()) %>%
        ungroup() %>%
        mutate(
            start = ifelse(dura > 1, start + index - 1, start), 
            end = start + 1) %>%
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
#' and start and end times expressed in minutes from the beginning
#' of the survey day.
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

    trips_with_home_activity_df %>%
        group_by(pcode) %>%
        mutate(index = row_number()) %>%
        mutate(
            start = pmin(convertToMinutes(depart_hour, depart_min), 1740),
            end = if_else(
                is.na(lead(index)) | lead(index) == 1,
                convertToMinutes(29, 0),
                convertToMinutes(lead(depart_hour), lead(depart_min))
            ), 
            end = pmin(end, 1740)
        ) %>%
        rename(space = destination) %>%
        select(pcode, space, start, end, activity)

}

#' Derive transport-mode sequences
#'
#' Converts trip and transport-leg records into transport-mode
#' sequences, with start and end times expressed in minutes
#' from the beginning of the survey day.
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
            start = pmin(convertToMinutes(depart_hour, depart_min)),
            end = pmin(convertToMinutes(arrival_hour, arrival_min))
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


# ----------------------------------------
# Helper functions

#' Convert hours and minutes to minutes
#'
#' Converts hour and minute values into total minutes, capped at
#' the specified maximum time.
#'
#' @param hour Numeric vector of hours.
#' @param minute Numeric vector of minutes.
#' @param max_time Maximum allowed time in minutes. Defaults to 1740
#'   (29:00).
#'
#' @return Numeric vector of times expressed in minutes.
#' @keywords internal
convertToMinutes <- function(hour, minute, max_time = 1740) {
    pmin(hour * 60 + minute, max_time)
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

    addInitialHomeActivities(config)
    expandActivitiesToHourlyIntervals(config)
    expandTripsToHourlyIntervals(config)
    expandTripsToHourlyIntervals(config, flows = TRUE)

    deriveCategoriesSequences(config)
}


