# Load one input (HTS) dataset
loadHTSFile <- function(config, dataset, vars) {
  message("Loading ", dataset, " data...")

  paths <- getInputFilePaths(config, dataset)

  mergeHtsFiles(paths, dataset, vars, config)
}


# Save dataset as rds or csv as intermediate files
saveHTSFile <- function(data, config, filename) {
  message("Saving ", filename, " data...")

  saveRDS(
    data,
    getOutputFilePath(config, paste0(filename, ".rds"), "intermediate")
  )

  readr::write_csv(
    data,
    getOutputFilePath(config, paste0(filename, ".csv"), "intermediate")
  )
}


processHTSDataset <- function(config, vars, dataset_name, output_name = dataset_name,
                              record_id = NULL, coem_ref = NULL) {

    data <- loadHTSFile(config, dataset_name, vars) 

    if (!is.null(record_id)) {
        data <- createUniqueCodes(data, col = record_id) %>%
            select(hcode, pcode, everything())
    } else {
        data <- data %>%
            mutate(hcode = createSurveyCode(TIRA, MP3, ECH)) %>%
            select(hcode, everything())
    }

    if (!is.null(coem_ref)) {
        data <- joinCOEM(data, coem_ref)
    }

    saveHTSFile(data, config, output_name)

    return(data)
}

cleanHTSFiles <- function(config) {

    message("Loading and cleaning HTS raw data files...")

    vars <- as.data.frame(
        as.list(config$variables_mapping),
        stringsAsFactors = FALSE
    ) %>%
        mutate(across(everything(), ~ replace_na(., "*")))

    # Households
    households <- processHTSDataset(
        config, vars, "households"
    )

    coem_ref <- createHouseholdWeightReference(households)
    saveHTSFile(coem_ref, config, "survey_weights")

    # Trips and persons
    trips <- processHTSDataset(
        config, vars, "trips",
		output_name = "trips_cleaned",
		record_id = "DP2",
        coem_ref = coem_ref
		) %>%
		toPullingSectors(config) 

    persons <- processHTSDataset(
        config, vars, "persons",
		output_name = "persons_weighted",
        record_id = "PP2",
        coem_ref = coem_ref
    ) %>% 
    completePersonInfo(config) %>%
    select(hcode, pcode, TIRA, moving_state, coem, 
        names(config$variables_mapping$socio_demographics))

    saveHTSFile(persons, config, "persons_weighted")

	# TODO: check whether this is used downstrem ; we might no need to save it as a file
    # Transport legs
    legs <- processHTSDataset(
        config, vars, "legs",
        record_id = "DP2"
    )

    # Combine trips and legs
    trips_legs <- combineTripsAndLegs(trips, legs) %>%
		normalizeActivities(config) %>%
		normalizeTransportModes(config) %>%
		select(hcode, pcode, TIRA, D1, D3, D4A, D4B, D7, transport_mode, activity_before, activity, D8A, D8B, coem) %>%
		renameTemporalVariables()

    saveHTSFile(trips_legs, config, "trips_with_legs")

    # Filter valid trips
    trips <- normalizeTrips(trips) %>%
		normalizeActivities(config) %>%
		select(hcode, pcode, TIRA, D1, D3, D4A, D4B, D7, activity_before, activity, D8A, D8B, coem) %>%
		renameTemporalVariables()

    saveHTSFile(trips, config, "trips_cleaned")

    invisible(list(
        trips = trips,
        households = households,
        persons = persons,
        legs = legs,
        trips_legs = trips_legs
    ))
}

renameTemporalVariables <- function(data) {
	data %>% 
		dplyr::rename(
			start_hour = D4A, 
			start_minutes = D4B, 
			end_hour = D8A, 
			end_minutes = D8B
		)	
}

completePersonInfo <- function(data, config) {
    socio_demographics_ref <- loadReferenceFile(config, "socio_demographics")

    mapping <- config$variables_mapping$socio_demographics
    
    rename_args <- rlang::set_names(
        unname(unlist(mapping)),
        names(mapping)  
    )

    data %>% 
        dplyr::rename(all_of(c(moving_state = config$variables_mapping$moving_state))) %>%
        # NA values mean data is missing, treat as not_mov (code 2)
        mutate(moving_state = coalesce(as.numeric(moving_state), 2)) %>%
        # Keep only valid codes (1=mover, 2=non-mover)
        # Remove codes 3 and 4 (non-considered moving states)
        filter(moving_state <= 2) %>%
        mapReferenceValues(socio_demographics_ref) %>%
        # Rename socio-demographic variables according to config_*.yaml
        dplyr::rename(!!!rename_args)
}

mapReferenceValues <- function(df, reference) {

    variables_to_map <- intersect(
        names(df),
        unique(reference$variable)
    )

    df %>%
        mutate(
            across(
                all_of(variables_to_map),
                ~ {
                    variable_ref <- reference %>%
                        filter(variable == cur_column())

                    plyr::mapvalues(
                        as.numeric(.x),
                        from = variable_ref$value,
                        to = variable_ref$desc_en,
                        warn_missing = FALSE
                    )
                }
            )
        )
}

normalizeActivities <- function(data, config) {
    activity_ref <- loadReferenceFile(config, "activities")

    data <- data %>%
        mutate(
            activity = plyr::mapvalues(
                as.numeric(D5),
                as.numeric(activity_ref$code),
                activity_ref$desc_en,
                warn_missing = FALSE
            )
        )

    if ("D2" %in% names(data)) {
        data <- data %>%
            mutate(
                activity_before = plyr::mapvalues(
                    as.numeric(D2),
                    as.numeric(activity_ref$code),
                    activity_ref$desc_en,
                    warn_missing = FALSE
                )
            )
    }

    return(data)
}

normalizeTransportModes <- function(data, config) {
	modes_ref <- loadReferenceFile(config, "modes")
	data %>%	
		mutate(T3 = replace_na(T3, 0)) %>%
		mutate(transport_mode = plyr::mapvalues(as.numeric(T3), as.numeric(modes_ref$code), modes_ref$desc_en, warn_missing = FALSE)) 
}

toPullingSectors <- function(data, config) {
	space_ref <- loadReferenceFile(config, "space")

	data %>%
		mutate(
			D3 = getPullingSector(D3),
			D7 = getPullingSector(D7)
		) %>%
		# Filter out trips going outside the studied territory
		filter(D3 %in% space_ref$DTIR & D7 %in% space_ref$DTIR)
}


createUniqueCodes <- function(data, col) {
  data %>%
    mutate(
      hcode = createSurveyCode(TIRA, .data[[col]], ECH),
      pcode = createSurveyCode(TIRA, .data[[col]], ECH, P0)
    )
}

joinCOEM <- function(df, coem_ref) {
	df %>% left_join(coem_ref, by=c('hcode'='hcode'))
}

#' Create household expansion-weight reference
#'
#' Extracts unique household identifiers and their expansion coefficients
#' (`coem`). These weights indicate how many households in the target
#' population are represented by each surveyed household.
#'
#' @param household_data Household survey dataset.
#'
#' @return A data frame containing household identifiers (`hcode`)
#'   and their expansion coefficients (`coem`).
createHouseholdWeightReference <- function(household_data) {
    household_data %>% 
        select(hcode, coem) %>%
        distinct()
}

#' Filter valid trips
#'
#' Selects the variables required for trip analysis, orders records
#' by household, person and trip, and removes trips with invalid
#' departure or arrival hours.
#'
#' @param trips Trip survey dataset.
#'
#' @return A filtered data frame containing trip information,
#'   temporal and spatial details, and survey expansion weights.
normalizeTrips <- function(trips) {
  trips %>%
	filter(D4A <= 28 & D8A <= 28) %>%
	mutate(D4B = roundToNearest5(D4B),
            D8B = roundToNearest5(D8B)) %>%
    arrange(hcode, pcode, D1) 
    
}

#' Combine trips and transport legs
#'
#' Enriches trip records with their corresponding transport legs
#' by joining both datasets using household, person, day and trip
#' identifiers. Departure and arrival minutes are rounded to the
#' nearest five-minute interval.
#'
#' @param trips Trip survey dataset.
#' @param legs Transport leg survey dataset.
#'
#' @return A data frame combining trip and leg information,
#'   including transport modes, spatial locations, temporal details
#'   and survey expansion weights.
combineTripsAndLegs <- function(trips, legs) {

  	message("Combining trips and transport legs...")
	join_keys <- c("hcode", "pcode", "D1")
	legs_cols <- setdiff(names(legs), names(trips))

  	trips %>%
		filter(D4A <= 28 & D8A <= 28) %>%
		mutate(D4B = roundToNearest5(D4B), D8B = roundToNearest5(D8B)) %>%
		left_join(
			legs %>% select(all_of(c(join_keys, legs_cols))),
			by = join_keys
		)

}

roundToNearest5 <- function(x) {
  remainder <- x %% 5
  as.integer(ifelse(
    remainder < 3,
    x - remainder,
    x + (5 - remainder)
  ))
}

#' Generate a household or person identifier
#'
#' Creates a unique survey identifier by concatenating its components,
#' with numeric components padded with leading zeros.
#'
#' The function supports two identifier formats:
#' \itemize{
#'   \item **Household code (`hcode`)**: three components
#'     (`TIRA`, `MP3` or `PP2`, `ECH`).
#'   \item **Person code (`pcode`)**: four components
#'     (`TIRA`, `PP2`, `ECH`, `P0`).
#' }
#'
#' The second component is optional. When it is missing (`NA`), it is
#' omitted from the generated identifier. The remaining components
#' retain their padding:
#' \itemize{
#'   \item First component: no padding.
#'   \item Second component: 3 digits.
#'   \item Third component: 4 digits.
#'   \item Fourth component: 2 digits.
#' }
#'
#' @param ... Identifier components, supplied in the expected order.
#'   Three components generate a household code; four generate a
#'   person code.
#'
#' @return A character vector containing the generated identifiers.
#'
#' @examples
#' createSurveyCode(TIRA, MP3, ECH)
#' createSurveyCode(TIRA, PP2, ECH, P0)
createSurveyCode <- function(...) {
    components <- list(...)

    if (length(components) < 3 || length(components) > 4) {
        stop("Expected either 3 or 4 components.")
    }

    val1 <- components[[1]]
    val2 <- components[[2]]
    val3 <- components[[3]]

    missing_val2 <- is.na(val2)

    result <- ifelse(
        missing_val2,
        paste0(
            val1,
            str_pad(val3, 4, pad = "0"),
            if (length(components) == 4) {
                str_pad(components[[4]], 2, pad = "0")
            } else {
                ""
            }
        ),
        paste0(
            val1,
            str_pad(val2, 3, pad = "0"),
            str_pad(val3, 4, pad = "0"),
            if (length(components) == 4) {
                str_pad(components[[4]], 2, pad = "0")
            } else {
                ""
            }
        )
    )

    result
}


getPullingSector <- function(x) (as.numeric(substr(x, 1, 3)))