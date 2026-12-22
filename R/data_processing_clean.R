#' Clean raw HTS datasets
#'
#' Loads and preprocesses HTS datasets by renaming variables, creating survey
#' identifiers, adding household weights, mapping reference values and
#' preparing the trips, persons and legs datasets. Saves intermediate
#' datasets and combines trips with their corresponding transport legs.
#'
#' Trips are retained when their arrival follows departure and their interval
#' overlaps the 04:00-28:00 survey day. Their recorded times are preserved in the
#' cleaned trip data; downstream derivations clip intervals to the survey-day
#' bounds. Trips wholly outside the time window or with arrival before
#' departure are removed. A separate spatial filter removes trips whose
#' origin or destination is outside the configured territory.
#'
#' @param config Configuration containing input files, variable mappings,
#'   reference files and output paths.
#'
#' @return A list of cleaned datasets.
#' @export
cleanHTSFiles <- function(config) {
    message("Loading and cleaning HTS raw data files...")

    input_data <- loadHTSFiles(config)

    if (!"households" %in% names(input_data)) {
        stop("The input files must include a 'households' dataset.")
    }

    # Process households first so their weights are available to every other table.
    processing_order <- c("households", setdiff(names(input_data), "households"))
    household_weights <- NULL
    cleaned_data <- list()

    for (dataset_name in processing_order) {
        message("Processing dataset: ", dataset_name)

        df <- input_data[[dataset_name]] %>%
            renameVariables(config, dataset_name) %>%
            applyFormatting(config, dataset_name) %>%
            createSurveyCode()



        if (dataset_name == "households") {
            household_weights <- createHouseholdWeightReference(df)
            next
        }

        if (is.null(household_weights)) {
            stop("Household weights must be derived before processing other datasets.")
        }

        df <- df %>%
            left_join(household_weights, by = "hcode")

        if (dataset_name == "trips") {

            space_ref <- getSpatialReference(config)

            # Keep valid trips overlapping the survey day. Sequence and hourly
            # derivations clip retained boundary-crossing trips to 04:00-28:00.
            df <- df %>%
                filter(
                    depart_hour * 60 + depart_min < SURVEY_DAY_END_MINUTES,
                    arrival_hour * 60 + arrival_min > SURVEY_DAY_START_MINUTES,
                    arrival_hour * 60 + arrival_min >= depart_hour * 60 + depart_min
                ) %>%
                mutate(
                    pulling_zone = mapFineZonesToPullingSectors(residential_zone, space_ref),
                    depart_min = roundToNearest5(as.numeric(depart_min)),
                    arrival_min = roundToNearest5(as.numeric(arrival_min)),
                    depart_hour = as.numeric(depart_hour),
                    arrival_hour = as.numeric(arrival_hour), 
                    origin = as.character(origin),
                    destination = as.character(destination)
                ) %>%
                mapActivitiesValues(config) %>%
                keepOnlyInternalTrips(config) %>%
                select(hcode, pcode, residential_zone, pulling_zone, trip_nb, origin, destination,
                    depart_hour, depart_min, arrival_hour, arrival_min, activity_before, activity,
                    household_weight) %>%
                arrange(hcode, pcode, trip_nb)

            saveIntermediateFile(df, config, "trips")
        }

        if (dataset_name == "persons") {
            space_ref <- getSpatialReference(config)
            df <- df %>%
                completePersonInfo(config) %>%
                mutate(pulling_zone = mapFineZonesToPullingSectors(residential_zone, space_ref)) %>%
                select(hcode, pcode, residential_zone, pulling_zone, moving_state, household_weight,
                    names(getVariableMapping(config, "socio_demographics"))) 

            saveIntermediateFile(df, config, "persons")
        }

        if (dataset_name == "legs") {
            df <- df %>%
                select(hcode, pcode, leg_nb, trip_nb, transport_mode, household_weight) %>%
                arrange(hcode, pcode, trip_nb, leg_nb)

            saveIntermediateFile(df, config, "legs")
        }

        cleaned_data[[dataset_name]] <- df
    }

    input_data <- cleaned_data

    trips_legs_df <- combineTripsAndLegs(input_data$trips, input_data$legs) %>%
        mapTransportModesValues(config)

    saveIntermediateFile(trips_legs_df, config, "trips_with_legs")


}

#' Rename mapped variables
#'
#' Renames variables according to the configuration mapping. Returns the
#' original dataset if no applicable mappings are found.
#'
#' @param data Input dataset.
#' @param config Configuration containing variable mappings.
#'
#' @return Dataset containing the selected and renamed variables.
#' @keywords internal
renameVariables <- function(data, config, dataset_name) {

    mapping <- getVariableMapping(config, dataset_name)

    if (is.null(mapping) || length(mapping) == 0) {
        return(data)
    }

    # Extract source column names from simple and structured mappings
    old_names <- purrr::map_chr(mapping, function(x) {
        if (is.list(x)) x$column else x
    })

    new_names <- names(mapping)

    # Keep only variables present in the dataset
    keep <- old_names %in% names(data)

    rename_args <- rlang::set_names(
        old_names[keep],
        new_names[keep]
    )

    data %>%
        dplyr::rename(!!!rename_args)
}

#' Apply configured formats to standardized dataset variables
#'
#' Variables not listed in `variable_formats` retain their mapped values.
#' Supports HHMM time values and regex capture formats.
#'
#' @keywords internal
applyFormatting <- function(data, config, dataset_name) {
    formats <- config$variable_formats
    if (is.null(formats)) return(data)

    for (format_name in names(formats)) {
        format <- formats[[format_name]]
        variables <- unlist(format$variables, use.names = FALSE)
        target_prefix <- paste0(dataset_name, ".")
        target_variables <- sub(
            target_prefix, "", variables[startsWith(variables, target_prefix)],
            fixed = TRUE
        )

        for (variable in intersect(target_variables, names(data))) {
            format_type <- format$format
            if (is.null(format_type)) format_type <- format_name
            format_type <- toupper(format_type)

            if (format_type == "HHMM") {
                if (!grepl("^(depart|arrival)_hour$", variable)) {
                    stop("HHMM format can only be applied to depart_hour or arrival_hour.", call. = FALSE)
                }

                time_type <- sub("_hour$", "", variable)
                minute_name <- paste0(time_type, "_min")
                if (minute_name %in% names(data)) next

                time_value <- stringr::str_pad(
                    as.character(data[[variable]]),
                    width = 4,
                    side = "left",
                    pad = "0"
                )
                data[[variable]] <- as.integer(substr(time_value, 1, 2))
                data[[minute_name]] <- as.integer(substr(time_value, 3, 4))

                invalid <- !is.na(time_value) & (
                    nchar(time_value) != 4 |
                    data[[minute_name]] > 59
                )
                if (any(invalid)) {
                    warning(
                        "Invalid HHMM values in column '", variable,
                        "' for ", time_type, " time. Example: ",
                        paste(head(unique(time_value[invalid]), 5), collapse = ", "),
                        call. = FALSE
                    )
                }
            } else if (format_type %in% c("REGEX", "PATTERN") || !is.null(format$pattern)) {
                if (is.null(format$pattern)) {
                    stop("Regex format '", format_name, "' requires a pattern.", call. = FALSE)
                }
                values <- as.character(data[[variable]])
                group <- format$group
                if (is.null(group)) group <- 1L
                group <- as.integer(group)
                if (length(group) != 1L || is.na(group) || group < 1L) {
                    stop("Invalid capture group in variable format '", format_name, "'.", call. = FALSE)
                }
                matches <- regmatches(values, regexec(format$pattern, values, perl = TRUE))
                data[[variable]] <- vapply(matches, function(match) {
                    capture_index <- group + 1L
                    if (length(match) < capture_index) NA_character_ else match[[capture_index]]
                }, character(1))
            } else {
                stop("Unsupported variable format '", format_type, "'.", call. = FALSE)
            }
        }
    }

    data
}

#' Create household expansion-weight reference
#'
#' Extracts unique household identifiers and their expansion weights.
#'
#' @param household_data Household survey dataset.
#'
#' @return A data frame containing household identifiers (`hcode`)
#'   and household weights (`household_weight`).
#' @export
createHouseholdWeightReference <- function(household_data) {
    household_data %>%
        select(hcode, household_weight) %>%
        distinct()
}

#' Assign trips to pulling sectors
#'
#' Converts trip origin and destination codes into pulling sectors
#' and retains only trips whose origin and destination are inside
#' the study territory.
#'
#' @param data Trip dataset.
#' @param config Configuration used to load the spatial reference data.
#'
#' @return Dataset containing trips within the study territory,
#'   with origin and destination expressed as pulling sectors.
#' @keywords internal
keepOnlyInternalTrips <- function(data, config) {
	space_ref <- getSpatialReference(config) %>%
        dplyr::select(residential_zones, pulling_sectors) %>%
        dplyr::mutate(
            residential_zones = as.character(residential_zones),
            pulling_sectors = as.character(pulling_sectors)
        ) %>%
        dplyr::distinct(residential_zones, pulling_sectors)

	data %>%
		# Filter out trips going outside the studied territory
		filter(
            origin %in% space_ref$residential_zones &
            destination %in% space_ref$residential_zones
        )
}

mapFineZonesToPullingSectors <- function(x, space_ref) {
    plyr::mapvalues(
        as.character(x),
        from = as.character(space_ref$residential_zones),
        to = as.character(space_ref$pulling_sectors),
        warn_missing = FALSE
    )
}

#' Complete and standardize person information
#'
#' Filters persons according to their moving state, maps socio-demographic
#' reference values, renames mapped variables, removes duplicate persons
#' and groups ages into broader categories.
#'
#' @param data Person survey dataset.
#' @param config Configuration containing variable mappings and reference files.
#'
#' @return Dataset containing one record per person with standardized
#'   socio-demographic information.
#' @keywords internal
completePersonInfo <- function(data, config) {
    socio_demographics_ref <- loadReferenceFile(config, "socio_demographics")
    socio_demographics_column <- getReferenceValueColumn(config, "socio_demographics")

    mapping <- getVariableMapping(config, "socio_demographics")
    
    rename_args <- rlang::set_names(
        unname(unlist(mapping)),
        names(mapping)  
    )

    data %>% 
        # Keep only valid codes (1=mover, 2=non-mover)
        # Remove codes 3 and 4 (non-considered moving states)
        filter(is.na(moving_state) | as.numeric(moving_state) <= 2) %>%
        # NA values mean data is missing, treat as not_mov (code 2)
        mutate(
            moving_state = if_else(
                coalesce(as.numeric(moving_state), 2) == 1,
                "moving",
                "stationary"
            )
        ) %>%
        mapReferenceValues(socio_demographics_ref, value_column = socio_demographics_column) %>%
        # Rename socio-demographic variables according to config_*.yaml
        dplyr::rename(!!!rename_args) %>%
        # Use age groups to reduce the risk of cross-identification
        ungroup() %>%
        distinct(pcode, .keep_all = TRUE) %>%
        mutate(
            age = as.numeric(age),
            age = cut(
                age,
                breaks = c(0, 18, 25, 35, 50, 65, Inf),
                labels = c("<18", "18-24", "25-34", "35-49", "50-64", "65+"),
                right = FALSE
            )
        )
}

#' Map coded variables to reference descriptions
#'
#' Replaces coded values with their corresponding English descriptions
#' using a reference table. Only variables present in both datasets
#' are processed.
#'
#' @param df Input dataset.
#' @param reference Reference table containing variable names, codes
#'   and English descriptions.
#'
#' @return Dataset with mapped variable values.
#' @keywords internal
mapReferenceValues <- function(df, reference, value_column) {

    if (!value_column %in% names(reference)) {
        stop("Reference value column not found: ", value_column, call. = FALSE)
    }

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
                        filter(variable == dplyr::cur_column())

                    plyr::mapvalues(
                        as.numeric(.x),
                        from = variable_ref$original_value,
                        to = variable_ref[[value_column]],
                        warn_missing = FALSE
                    )
                }
            )
        )
}

#' Map trip purposes to activity descriptions
#'
#' Converts departure and arrival purpose codes into activity descriptions
#' using the configured activity reference table.
#'
#' @param data Trip dataset.
#' @param config Configuration used to load the activity reference.
#'
#' @return Dataset with `activity_before` and `activity` columns.
#' @keywords internal
mapActivitiesValues <- function(data, config) {
    activity_ref <- loadReferenceFile(config, "activities")
    value_column <- getReferenceValueColumn(config, "activities")

    if (!value_column %in% names(activity_ref)) {
        stop("Activity reference column not found: ", value_column, call. = FALSE)
    }

    data <- data %>%
        mutate(
            activity = plyr::mapvalues(
                as.numeric(arrival_purpose),
                as.numeric(activity_ref$code),
                activity_ref[[value_column]],
                warn_missing = FALSE
            ),
            activity_before = plyr::mapvalues(
                as.numeric(depart_purpose),
                as.numeric(activity_ref$code),
                activity_ref[[value_column]],
                warn_missing = FALSE
            )
        )

    return(data)
}

#' Map transport mode codes to descriptions
#'
#' Replaces transport mode codes with their corresponding descriptions
#' using the configured transport mode reference table. Missing codes
#' are treated as zero before mapping.
#'
#' @param data Transport leg dataset.
#' @param config Configuration used to load the transport mode reference.
#'
#' @return Dataset with mapped transport mode descriptions.
#' @keywords internal
mapTransportModesValues <- function(data, config) {
	modes_ref <- loadReferenceFile(config, "transport_modes")
	value_column <- getReferenceValueColumn(config, "transport_modes")

	if (!value_column %in% names(modes_ref)) {
		stop("Transport-mode reference column not found: ", value_column, call. = FALSE)
	}

	data %>%	
		mutate(
            transport_mode = as.numeric(transport_mode),
            transport_mode = tidyr::replace_na(transport_mode, 0),
            transport_mode = plyr::mapvalues(
                as.numeric(transport_mode), 
                as.numeric(modes_ref$code), 
                modes_ref[[value_column]],
                warn_missing = FALSE)
            ) 
}


#' Combine trips and transport legs
#'
#' Enriches trip records with their corresponding transport leg information
#' by joining both datasets using household, person and leg identifiers.
#'
#' @param trips Trip survey dataset.
#' @param legs Transport leg survey dataset.
#'
#' @return A dataset combining trip and transport leg information.
#' @keywords internal
combineTripsAndLegs <- function(trips, legs) {

  	message("Combining trips and transport legs...")
	join_keys <- c("hcode", "pcode", "trip_nb")
	legs_cols <- setdiff(names(legs), names(trips))

  	trips %>% left_join(
	        legs %>% select(all_of(c(join_keys, legs_cols))),
			by = join_keys
		)
}

#' Create household and person survey identifiers
#'
#' Generates a household identifier (`hcode`) from the pulling zone,
#' record identifier and sample number. When a person column is present,
#' also generates a person identifier (`pcode`).
#'
#' @param data Survey dataset containing the record identifier, pulling
#'   zone and sample number, and optionally person number.
#'
#' @return Dataset with generated household and, when applicable,
#'   person identifiers.
#' @keywords internal
createSurveyCode <- function(data) {

    pulling_zone_code <- if ("pulling_zone" %in% names(data)) {
        str_pad(data$pulling_zone, 3, pad = "0")
    } else {
        ""
    }

    data <- data %>%
        mutate(
            hcode = paste0(
                pulling_zone_code,
                residential_zone,
                str_pad(sample, 4, pad = "0")
            )
        )

    if ("person" %in% names(data)) {
        data <- data %>%
            mutate(
                pcode = paste0(
                    hcode,
                    str_pad(person, 2, pad = "0")
                )
            )
    }

    return(data)
}

#' Round a value to the nearest multiple of five
#'
#' Rounds a numeric value to the nearest multiple of five.
#' Values with a remainder smaller than 3 are rounded down;
#' other values are rounded up.
#'
#' @param x Numeric vector of values to round.
#'
#' @return An integer vector containing the rounded values.
#'
#' @keywords internal
roundToNearest5 <- function(x) {
  remainder <- x %% 5
  as.integer(ifelse(
    remainder < 3,
    x - remainder,
    x + (5 - remainder)
  ))
}
