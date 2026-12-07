
#' Add aggregation and counting metadata to indicator results
#'
#' Appends the temporal and spatial aggregation settings and counting unit
#' to the indicator data frame.
#' @keywords internal
addIndicatorMetadata <- function(data, 
    aggregate_time, 
    aggregate_space, 
    object = NULL
) {
    data %>%
        mutate(
            aggregate_time = aggregate_time,
            aggregate_space = aggregate_space, 
            object = object
        )
}


#' Get grouping variables for mobility calculations
#'
#' Returns the spatial and temporal variables to group by, based on the
#' requested aggregation levels.
#' @keywords internal
getMobilityGroupVars <- function(
    aggregate_time = FALSE,
    aggregate_space = FALSE
) {

    spatial_vars <- if (aggregate_space) {
        character()
    } else {
        "destination"
    }

    temporal_vars <- if (aggregate_time) {
        character()
    } else {
        c("start", "end")
    }

    c(spatial_vars, temporal_vars)
}


#' Calculate weighted mobility counts
#'
#' Calculates weighted counts of trips or distinct movers for the specified
#' grouping variables. For movers, each person is counted only once within
#' each group. Counts are weighted using the survey expansion coefficient
#' (`household_weight`).
#' @keywords internal
getMobilityCounts <- function(data, counting_unit, group_vars) {

    if (!counting_unit %in% c("trips", "movers")) {
        stop("counting_unit must be 'trips' or 'movers'.")
    }

    if (counting_unit == "movers") {
        data <- data %>%
            distinct(
                across(all_of(c("pcode", group_vars))),
                .keep_all = TRUE
            )
    }

    data %>%
        group_by(across(all_of(group_vars))) %>%
        summarise(
            count = sum(household_weight, na.rm = TRUE),
            .groups = "drop"
        )
}