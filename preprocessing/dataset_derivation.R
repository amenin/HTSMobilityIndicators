
#' Estimate population by spatial sector
#'
#' Estimates the total population represented by the HTS survey for each
#' spatial sector (`TIRA`), using the survey expansion coefficient (`coem`).
#' The population is broken down into movers (people who made at least one
#' trip during the survey day) and non-movers (people who made no trips).
#'
#' Missing movement-status values are treated as non-movers. Records with
#' other status codes are excluded.
#'
#' If an activity-class reference file is available, also estimates
#' the population by person class.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves `population.rds` in the intermediate data directory.

estimatePopulationBySpatialPartition <- function(config) {
    persons_df <- getIntermediateFile(config, "persons_weighted.rds")

    if (is.null(persons_df)) {
        stop("Please check the prepare_data.R workflow.")
    }

    space_ref <- loadReferenceFile(config, "space")


    for (partition in config$spatial_partitions) {
        data_df <- persons_df %>% mutate(
            sector = toSpatialPartition(TIRA, partition, space_ref)
        )

        result_df <- estimatePopulationBySector(data_df, partition)

        file_name <- paste0(partition,'_population.rds')
        saveRDS(result_df, getOutputFilePath(config, file_name, 'intermediate'))
    }
}

estimatePopulationBySector <- function(data, partition) {
    message(paste("Estimating population per sector in partition", partition))
  
    data %>%
        # Aggregate by spatial location (TIRA) and movement status
        # Sum the expansion weights (coem) to get total population
        group_by(sector, moving_state) %>%
        summarise(total = sum(coem)) %>%
        # Convert from long format (one row per status) to wide format (columns for each status)
        spread(moving_state, total) %>%
        rename(
            moving_people = '1', 
            stationary_people = '2'
        ) %>%
        mutate(population = moving_people + stationary_people) 
} 

# TODO: revise these two methods as it uses act_class_ref.rds, check where and whether it is being created
#' Estimate population by spatial sector and activity class
#'
#' Estimates the population represented by the HTS survey for each
#' spatial sector and activity class, using the survey expansion
#' coefficient (`coem`).
#'
#' The calculation is performed only if an activity-class reference
#' file (`act_class_ref.rds`) is available.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves `pop_class.rds` in the intermediate data directory.
estimatePopulationPerActivityClass <- function(config) {
    persons_df <- getIntermediateFile(config, "persons_weighted.rds")

    if (is.null(persons_df)) {
        stop("Please check the prepare_data.R workflow.")
    }

    message("Estimating population per pulling sector and activity class...")

    class_path <- getOutputFilePath(config, 'act_class_ref.rds', 'intermediate')

    if (file.exists(class_path)) {
        print("Computing population per activity class...")
        class_ref <- readRDS(class_path)
        
        # This computes population broken down by both spatial location and person class
        computePopulationPerClass(df = persons_df, class_ref = class_ref, 
                                    file_name = getOutputFilePath(config, 'pop_class.rds', 'intermediate'),
                                    config = config)
    }
}

## -----------------------------------------------------------------------------------------------------
# once the trajectories are classified, the population per class can be calculated through this function
# df : table personne
# class_ref : the classes of people according to activities or modes of transport
computePopulationPerClass <- function(df, class_ref, file_name){
  population_df <- df %>%
    # this should be taken care of on cleaning.R 
    # mutate(hcode = getHCode(TIRA, PP2, ECH), pcode = getPCode(TIRA, PP2, ECH, P0)) %>%
    left_join(class_ref, by = c('pcode')) %>%
    left_join(coem_ref, by = c('hcode')) %>%
    select(TIRA, P25, coem, class) %>%
    mutate(P25 = replace_na(P25, 2)) %>% # if the person did not report what they were doing in the eve we assume they did not move
    filter(P25 <= 2) %>% # we remove the codes for non-considered displacements, i.e. 3 and 4
    group_by(TIRA, P25, class) %>%
    summarise(total = sum(coem)) %>%
    spread(P25, total) %>%
    rename(pop = '1', not_mov = '2') %>%
    mutate(pop = ifelse(is.na(pop), not_mov, pop), class = replace_na(class, 'not_mov')) %>%
    select(TIRA, class, pop) %>%
    rename(code = TIRA)
  
  saveRDS(population_df, file_name)
  print(paste('Saved as', file_name))
}


#' Add initial home-activity records
#'
#' HTS trip records start with the first departure of the day and do not
#' explicitly represent the activity at home before that departure.
#' This function inserts an initial record representing that home activity.
#'
#' The operation:
#' \itemize{
#'   \item Rounds departure and arrival minutes to the nearest 5-minute interval.
#'   \item Inserts an empty record before the first trip of each person.
#'   \item Populates household and person identifiers from the first trip.
#'   \item Sets the activity code (`D5`) from the purpose at the next location (`D2`).
#'   \item Sets the location (`D7`) from the origin of the first trip (`D3`).
#'   \item Sets the activity end time from the first departure time (`D4A`, `D4B`),
#'         using 04:00 as the initial time.
#' }
#'
#' The resulting dataset contains the original trip records plus one initial
#' home-activity record per person. It is used for activity and presence
#' indicator calculations.
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves `trips_with_home_activity.rds` in the intermediate
#'   data directory. Does not return a data frame.
#'
#' @seealso [expandActivitiesToHourlyIntervals()]
#' @export
addInitialHomeActivities <- function(config) {
    trips_df <- getIntermediateFile(config, "trips_cleaned.rds")

    if (is.null(trips_df)) {
        stop("Please check the prepare_data.R workflow.")
    }

    message("Adding initial home activity records...")
 
    trips_expanded <- trips_df %>%
        group_by(pcode) %>%
        group_modify(~ {
            first_trip <- slice_head(.x, n = 1)

            initial_home <- first_trip %>%
            mutate(across(everything(), ~ .x[NA_integer_])) %>%
            mutate(
                TIRA = first_trip$TIRA[[1]],
                D1 = first_trip$D1[[1]],
                D7 = first_trip$D3[[1]],
                activity = first_trip$activity_before[[1]],
                start_hour = 4,
                start_minutes = 0,
                end_hour = first_trip$start_hour[[1]],
                end_minutes = first_trip$start_minutes[[1]],
                coem = first_trip$coem[[1]]
            )

            bind_rows(initial_home, .x)
        }) %>%
        ungroup()

    saveRDS(trips_expanded, getOutputFilePath(config, 'trips_with_home_activity.rds', 'intermediate'))
}

#' Expand activity intervals into hourly intervals
#'
#' Splits each activity or stay interval into one row per hour,
#' using the arrival hour (D8A) of the current trip and the departure
#' hour (D4A) of the next trip to determine the interval boundaries.
#'
#' For the last activity of the day, hour 29 is used as the end
#' boundary. Each generated row represents one hour spent at the
#' associated location, retaining the person, activity, spatial
#' information, and expansion weight.
#'
#' @param config Project configuration loaded from a YAML file.
#' 
#' @return Saves `hourly_activity_intervals.rds` in the intermediate
#'   data directory. Does not return a data frame.

expandActivitiesToHourlyIntervals <- function(config){

    trips_expanded_df <- getIntermediateFile(config, "trips_with_home_activity.rds")

    if (is.null(trips_expanded_df)) {
        stop("Please check the prepare_data.R workflow.")
    }

    temp_df <- trips_expanded_df %>%
        group_by(pcode) %>%
        mutate(start = start_hour, 
            end = ifelse(is.na(lead(end_hour)), 29, lead(end_hour)),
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

    space_ref <- loadReferenceFile(config, "space")
    for (partition in config$spatial_partitions) {
        data_df <- temp_df %>%
            mutate(destination_sector = toSpatialPartition(D7, partition, space_ref)) %>%
            select(-D7)
        
        file_name <- paste0(partition, '_hourly_activity_intervals.rds') # Add partition to the name 
        saveRDS(data_df, getOutputFilePath(config, file_name, 'intermediate'))
    }
}

#' Expand trips into hourly intervals
#'
#' Splits each trip into hourly intervals based on its departure and arrival
#' hours (`D4A` and `D8A`). Each resulting row represents one hour of a trip.
#'
#' The expanded records retain the person identifier, temporal boundaries,
#' expansion weight, activity code, transport mode code, and spatial
#' information.
#'
#' When `flows` is `TRUE`, origin and destination sectors are retained
#' instead of a single destination sector, allowing the resulting data
#' to be used for hourly origin-destination flow calculations.
#'
#' The resulting dataset is saved in the intermediate data directory.
#'
#' @param config Project configuration loaded from a YAML file.
#' @param flows Logical. If `TRUE`, preserves origin and destination
#'   sectors and the trip identifier for flow calculations.
#'   Defaults to `FALSE`.
#'
#' @return Saves one of the following files in the intermediate data directory:
#'   \itemize{
#'     \item `hourly_trip_intervals.rds` when `flows = FALSE`.
#'     \item `hourly_od_flows.rds` when `flows = TRUE`.
#'   }
#'   The function does not return a data frame.
expandTripsToHourlyIntervals <- function(config, flows = FALSE) {
    trips_legs_df <- getIntermediateFile(config, "trips_with_legs.rds")

    if (is.null(trips_legs_df)) {
        stop("Please check the prepare_data.R workflow.")
    }

    temp_df <- trips_legs_df %>%
        group_by(pcode) %>%
        mutate(start = start_hour, end = start_hour,
            dura = end - start, 
            times = ifelse(dura == 0, 1, trunc(dura)))
    
    # replicate the rows according to each displacement duration
    temp_df <- temp_df[rep(seq_len(nrow(temp_df)), temp_df$times),]
    
    temp_df <- temp_df %>%
        # distinct_at(distinct_vars(flows = flows), .keep_all = TRUE) %>%
        group_by_at(group_vars(trajet = TRUE, flows = flows)) %>%
        mutate(index = row_number()) %>%
        ungroup() %>%
        mutate(
            start = ifelse(dura > 1, start + index - 1, start), 
            end = start + 1) %>%
        select(select_vars(trajet = TRUE, flows = flows)) 
        
    if (flows) {
        temp_df <- temp_df %>% 
            dplyr::rename(trip_number = D1)
    }

    space_ref <- loadReferenceFile(config, "space")
    for (partition in config$spatial_partitions) {
        data_df <- temp_df %>%
            mutate(destination_sector = toSpatialPartition(D7, partition, space_ref)) %>%
            select(-D7)

        if (flows) {
            data_df <- data_df %>%
                mutate(origin_sector = toSpatialPartition(D3, partition, space_ref)) %>%
                select(-D3)
        }
        
        file_name <- if (flows) "hourly_od_flows.rds" else "hourly_trip_intervals.rds"
        file_name <- paste0(partition, "_", file_name) # Add partition to the name 
        saveRDS(data_df, getOutputFilePath(config, file_name, 'intermediate'))
    }
}

deriveActivitySequences <- function(config) {
    trips_with_home_activity_df <- getIntermediateFile(config, "trips_with_home_activity.rds")

    if (is.null(trips_with_home_activity_df)) {
        stop("Missing necessary intermediate file. Please check the prepare_data.R workflow.")
    }

    trips_with_home_activity_df %>%
        group_by(pcode) %>%
        mutate(index = row_number()) %>%
        mutate(
            start = pmin(convertToMinutes(start_hour, start_minutes), 1740),
            end = if_else(
                is.na(lead(index)) | lead(index) == 1,
                convertToMinutes(29, 0),
                convertToMinutes(lead(start_hour), lead(start_minutes))
            ), 
            end = pmin(end, 1740)
        ) %>%
        rename(space = D7) %>%
        select(pcode, space, start, end, activity)

}

deriveTransportModeSequences <- function(config) {
    trips_with_legs_df <- getIntermediateFile(config, "trips_with_legs.rds")

    if (is.null(trips_with_legs_df)) {
        stop("Please check the prepare_data.R workflow.")
    }

    trips_with_legs_df %>% 
        mutate(
            start = pmin(convertToMinutes(start_hour, start_minutes)),
            end = pmin(convertToMinutes(end_hour, end_minutes))
        ) %>%
        select(pcode, start, end, transport_mode)
}

deriveCategoriesSequences <- function(config) {
    activity_sequences <- deriveActivitySequences(config)
    transport_mode_sequences <- deriveTransportModeSequences(config)

    bind_rows(activity_sequences, transport_mode_sequences) %>%
        arrange(pcode, start, end) %>%
        mutate(
            transport_mode = replace_na(transport_mode, "stay"),
            activity = replace_na(activity, "moving"),
            space = replace_na(as.character(space), "*")
        ) %>% 
        saveRDS(getOutputFilePath(
            config, "category_sequences.rds", 'intermediate'))
}


# ----------------------------------------
# Helper functions

convertToMinutes <- function(hour, minute, max_time = 1740) {
    pmin(hour * 60 + minute, max_time)
}

group_vars <- function(trajet = FALSE, flows = FALSE) {
  vars <- c('pcode')
  vars <- if (flows) c(vars, 'D3', 'D7') else c(vars, 'D7')
  vars <- c(vars, 'start', 'end', 'dura')
  vars <- if (trajet) c(vars, 'D1') else vars
}

select_vars <- function(trajet = FALSE, flows = FALSE){
  vars <- c('pcode')
  vars <- if (flows) c(vars, 'D3', 'D7', 'D1') else c(vars, 'D7')
  vars <- c(vars, 'start', 'end', 'coem')
  # vars <- if (args$class) c(vars, 'class') else vars
  if (trajet) c(vars, 'transport_mode', 'activity') else c(vars, 'activity')
}

distinct_vars <- function(flows = FALSE){
  vars <- c('pcode')
  vars <- if (flows) c(vars, 'D3', 'D7') else c(vars, 'D7')
  c(vars, 'D1', 'transport_mode', 'activity', 'start', 'end', 'dura')
}

toSpatialPartition <- function(x, target, space_ref) {
  plyr::mapvalues(
    x,
    from = space_ref$DTIR,
    to = space_ref[[target]],
    warn_missing = FALSE
  )
}

#' Main entry point for generating derived datasets
#'
#' Runs the processing steps required to generate the derived datasets
#' used by the indicator calculations:
#' \itemize{
#'   \item Estimates population by spatial sector.
#'   \item Adds initial home-activity records.
#'   \item Expands activities into hourly intervals.
#'   \item Expands trips into hourly intervals.
#'   \item Organize trips into sequences of stays and moves 
#' }
#'
#' @param config Project configuration loaded from a YAML file.
#'
#' @return Saves the derived datasets in the intermediate data directory.
prepareDerivedDatasets <- function(config) {
    estimatePopulationBySpatialPartition(config)

    addInitialHomeActivities(config)
    expandActivitiesToHourlyIntervals(config)
    expandTripsToHourlyIntervals(config)
    expandTripsToHourlyIntervals(config, flows = TRUE)

    deriveCategoriesSequences(config)
}


