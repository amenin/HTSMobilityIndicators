#' Calculate presence indicators
#'
#' Calculates and combines presence indicators across spatial and temporal
#' aggregation levels, including attractiveness, fluctuation, density,
#' general presence, and presence by activity or transport mode.
#'
#' @param sectors_surface_df Data frame containing spatial sector areas.
#' @param population_df Data frame containing population data.
#' @param hourly_activities_df Data frame containing hourly activity intervals.
#' @param hourly_trips_df Data frame containing hourly trip intervals.
#'
#' @return A data frame containing the calculated indicators in long format,
#'   with indicator type, value, category, and aggregation metadata.
#'
#' @export
calculatePresenceIndicators <- function(
    sectors_surface_df,
    population_df,
    hourly_activities_df,
    hourly_trips_df
) {
    results <- list(
        calculateAttractiveness(population_df, hourly_trips_df) %>%
            addIndicatorMetadata(TRUE, FALSE),

        calculateFluctuation(population_df, hourly_activities_df) %>%
            addIndicatorMetadata(FALSE, FALSE),

        calculateFluctuation(population_df, hourly_activities_df, aggregate_time = TRUE) %>%
            addIndicatorMetadata(TRUE, FALSE),

        calculateDensity(sectors_surface_df, hourly_activities_df) %>%
            addIndicatorMetadata(FALSE, FALSE),

        calculateGeneralPresence(hourly_activities_df) %>%
            addIndicatorMetadata(FALSE, FALSE),

        calculateGeneralPresence(hourly_activities_df, aggregate_time = TRUE) %>%
            addIndicatorMetadata(TRUE, FALSE),

        calculateGeneralPresence(hourly_activities_df, aggregate_space = TRUE) %>%
            addIndicatorMetadata(FALSE, TRUE),

        calculateGeneralPresence(hourly_activities_df, aggregate_time = TRUE, aggregate_space = TRUE) %>%
            addIndicatorMetadata(TRUE, TRUE),

        calculatePresenceByCategory(hourly_activities_df, "activity") %>%
            addIndicatorMetadata(FALSE, FALSE),

        calculatePresenceByCategory(hourly_activities_df, "activity", aggregate_time = TRUE) %>%
            addIndicatorMetadata(TRUE, FALSE),

        calculatePresenceByCategory(hourly_activities_df, "activity", aggregate_space = TRUE) %>%
            addIndicatorMetadata(FALSE, TRUE),

        calculatePresenceByCategory(hourly_activities_df, "activity", aggregate_time = TRUE, aggregate_space = TRUE) %>%
            addIndicatorMetadata(TRUE, TRUE),

        calculatePresenceByCategory(hourly_trips_df, "transport_mode") %>%
            addIndicatorMetadata(FALSE, FALSE),

        calculatePresenceByCategory(hourly_trips_df, "transport_mode", aggregate_time = TRUE) %>%
            addIndicatorMetadata(TRUE, FALSE),

        calculatePresenceByCategory(hourly_trips_df, "transport_mode", aggregate_space = TRUE) %>%
            addIndicatorMetadata(FALSE, TRUE),

        calculatePresenceByCategory(hourly_trips_df, "transport_mode", aggregate_time = TRUE, aggregate_space = TRUE) %>%
            addIndicatorMetadata(TRUE, TRUE)
    )

    merged_df <- dplyr::bind_rows(results)

    merged_df %>%
        pivot_longer(
            cols = c(attractiveness, fluctuation, density, presence),
            names_to = "indicator_type",
            values_to = "value",
            values_drop_na = TRUE
        ) %>%
        mutate(category = coalesce(activity, transport_mode)) %>%
        select(-activity, -transport_mode)

}

#' Calculate the attractiveness indicator
#'
#' Measures the relative attractiveness of each spatial sector based on the
#' number of movers visiting it over the survey day, compared with its resident
#' population and the corresponding ratio for the whole territory.
#'
#' The indicator is calculated as:
#'
#' \deqn{A_s = \frac{V_s}{P_s} \times \frac{P_{total}}{V_{total}}}
#'
#' where:
#' \itemize{
#'   \item `V_s` is the weighted number of distinct movers visiting sector `s`.
#'   \item `P_s` is the estimated resident population of sector `s`.
#'   \item `P_total` is the estimated population of the whole territory.
#'   \item `V_total` is the weighted number of distinct movers visiting the
#'         territory, each counted only once.
#' }
#'
#' A value greater than 1 indicates that the sector attracts a relatively
#' larger number of visitors than its resident population would suggest.
#' A value below 1 indicates the opposite.
#'
#' Only movers are considered. People who stayed at home throughout the survey
#' day are therefore excluded from the visitor counts.
#'
#' @param population_df Data frame containing the estimated population of each
#'   spatial sector. Must include `sector` and `population` columns.
#' @param hourly_trips_df Data frame containing hourly trip records for movers.
#'   Must include `pcode`, `coem`, `destination`, `start` and `end`.
#'
#' @return A data frame containing the spatial sector identifier
#'   (`destination`) and its attractiveness value.
#'
#' @seealso [getMobilityCounts()]
#' @export
calculateAttractiveness <- function(
    population_df,
    hourly_trips_df
) {
    message('Computing ATTRACTIVENESS indicator. Space: disaggregate. Time: aggregate.')
    
    total_res <- sum(population_df$population) # the territory's population

    visitors_df <- getMobilityCounts(
        hourly_trips_df,
        counting_unit = "movers",
        group_vars = "destination"
    )

    # Count each mover only once across the whole region
    total_visitors <- getMobilityCounts(
        hourly_trips_df,
        counting_unit = "movers",
        group_vars = character()
    ) %>%
        pull(count)

    visitors_df %>%
        left_join(population_df, by = c('destination'='sector')) %>%
        mutate(
            attractiveness = (count / population) *
                (total_res / total_visitors)
        ) %>%
        select(destination, attractiveness)

}


#' Calculate the presence fluctuation indicator
#'
#' Measures the variation in the number of people present in each spatial
#' sector relative to its estimated resident population.
#'
#' The fluctuation rate is calculated as:
#'
#' \deqn{F_{s,t} = \frac{V_{s,t} - P_s}{P_s}}
#'
#' where:
#' \itemize{
#'   \item `V_s,t` is the weighted number of people present in sector `s`
#'         during time interval `t`.
#'   \item `P_s` is the estimated resident population of sector `s`.
#' }
#'
#' When time is aggregated, the indicator represents the daily presence
#' relative to the resident population. Otherwise, it is calculated for each
#' hourly interval.
#'
#' The activity dataset includes people who stayed at home throughout the
#' survey day, so their presence is included in the calculation.
#'
#' @param population_df Data frame containing the estimated population of each
#'   spatial sector. Must include `sector` and `population` columns.
#' @param hourly_activities_df Data frame containing hourly activity records.
#'   Must include `pcode`, `coem`, `destination`, `start` and `end`.
#' @param aggregate_time Logical. If `TRUE`, aggregates presence over the
#'   whole day for each sector. Otherwise, calculates the indicator for each
#'   hourly interval.
#'
#' @return A data frame containing the spatial sector identifier and the
#'   fluctuation value, with temporal columns when time is disaggregated.
#'
#' @seealso [getMobilityCounts()]
#' @export 
calculateFluctuation <- function(
    population_df, 
    hourly_activities_df,
    aggregate_time = FALSE
) {
    message(paste('Computing PRESENCE FLUCTUATION indicator. Space: disaggregate. Time:', ifelse(aggregate_time, 'aggregate.', 'disaggregate.')))

    visitors_df <- getMobilityCounts(
        hourly_activities_df,
        counting_unit = "movers",
        group_vars = getMobilityGroupVars(
            aggregate_time = aggregate_time,
            aggregate_space = FALSE
        )
    )

    visitors_df %>% 
        left_join(
            population_df,
            by = c("destination" = "sector")
        ) %>%
        conditionalTemporalGroupBy(aggregate_time) %>%
        summarise(
            fluctuation = (sum(count) - first(population)) /
                        first(population),
            .groups = "drop"
        ) 
}


#' Calculate the presence density indicator
#'
#' Estimates the density of people present in each spatial sector, expressed
#' as the number of people per square kilometer.
#'
#' Density is calculated by dividing the weighted number of people present
#' in a sector by its surface area.
#'
#' When time is aggregated, the indicator represents the daily presence
#' density. Otherwise, it is calculated for each hourly interval.
#'
#' The activity dataset includes people who stayed at home throughout the
#' survey day, so their presence is included in the calculation.
#'
#' @param sectors_surface_df Data frame containing the surface area of each
#'   spatial sector. Must include `code` and `sqkm` columns.
#' @param hourly_activities_df Data frame containing hourly activity records.
#'   Must include `pcode`, `coem`, `destination`, `start` and `end`.
#' @param aggregate_time Logical. If `TRUE`, aggregates presence over the
#'   whole day for each sector. Otherwise, calculates the indicator for each
#'   hourly interval.
#'
#' @return A data frame containing the spatial sector identifier and the
#'   presence density, with temporal columns when time is disaggregated.
#'
#' @seealso [getMobilityCounts()]
#' @export 
calculateDensity <- function(
    sectors_surface_df,
    hourly_activities_df,
    aggregate_time = FALSE
) {
    message(paste('Computing PRESENCE DENSITY indicator. Space: disaggregate. Time:', ifelse(aggregate_time, 'aggregate.', 'disaggregate.')))

    visitors_df <- getMobilityCounts(
        hourly_activities_df,
        counting_unit = "movers",
        group_vars = getMobilityGroupVars(
            aggregate_time = aggregate_time,
            aggregate_space = FALSE
        )
    )

    visitors_df %>%
        left_join(sectors_surface_df, by=c("destination"="code")) %>%
        conditionalTemporalGroupBy(aggregate_time) %>%
        summarise(
            density = as.numeric(sum(count) / sqkm),
            .groups = "drop"
        ) 
}

#' Calculate general presence
#'
#' Counts the weighted number of people present in spatial sectors over time.
#'
#' Presence can be calculated for each sector and hourly interval, aggregated
#' over the day, aggregated across the whole territory, or aggregated across
#' both space and time.
#'
#' The calculation uses activity records, which represent where people are
#' present during the survey day. It therefore includes people who stayed at
#' home throughout the day.
#'
#' @param hourly_activities_df Data frame containing hourly activity records.
#'   Must include `pcode`, `coem`, `destination`, `start` and `end`.
#' @param aggregate_time Logical. If `TRUE`, aggregates presence over the
#'   whole day. Otherwise, retains hourly intervals.
#' @param aggregate_space Logical. If `TRUE`, aggregates presence across all
#'   spatial sectors. Otherwise, retains sector-level results.
#'
#' @return A data frame containing the presence count and the spatial and
#'   temporal dimensions selected for the calculation.
#'
#' @seealso [getMobilityCounts()]
#' @export 
calculateGeneralPresence <- function(
    hourly_activities_df, 
    aggregate_time = FALSE,
    aggregate_space = FALSE
) {
    message(paste('Computing PRESENCE indicator. Space:',
        ifelse(aggregate_space, 'aggregate.', 'disaggregate.'),
        'Time:', 
        ifelse(aggregate_time, 'aggregate.', 'disaggregate.')))

    visitors_df <- getMobilityCounts(
        hourly_activities_df,
        counting_unit = "movers",
        group_vars = getMobilityGroupVars(
            aggregate_time = aggregate_time,
            aggregate_space = FALSE
        )
    )

    if (aggregate_space) {
        result_df <- visitors_df %>%
            conditionalSpatioTemporalGroupBy(aggregate_time, aggregate_space) %>%
            summarise(
                presence = sum(count) 
            )
    } else {
        result_df <- visitors_df %>%
            conditionalTemporalGroupBy(aggregate_time) %>%
            summarise(
                presence = sum(count), 
                .groups = "drop"
            )
    }

    if (!aggregate_time & !aggregate_space) {
        complete <- result_df %>% checkTemporalCompleteness()

        if (!complete) {
            result_df <- completeHourlyData(
                result_df, 
                value_col = "presence"
            )
        }
    }

    return(result_df)
}

#' Calculate presence by category
#'
#' Counts the weighted number of people associated with each category in a
#' given spatial and temporal context.
#'
#' Categories can describe activities performed at a location or transport
#' modes used during trips. A person can contribute to multiple categories:
#' their survey weight is counted in each category in which they appear.
#'
#' The input dataset determines the meaning of the resulting indicator:
#' activity records describe presence at locations, while trip records
#' describe movements between locations.
#'
#' @param reference_df Data frame containing hourly activity or trip records.
#'   Must include `pcode`, `coem`, `destination`, `start`, `end` and
#'   the specified category column.
#' @param category_col Character string specifying the column containing
#'   the activity or transport-mode categories.
#' @param aggregate_time Logical. If `TRUE`, aggregates presence over the
#'   whole day. Otherwise, retains hourly intervals.
#' @param aggregate_space Logical. If `TRUE`, aggregates presence across all
#'   spatial sectors. Otherwise, retains sector-level results.
#'
#' @return A data frame containing the category-specific presence counts and
#'   the spatial and temporal dimensions selected for the calculation.
#'
#' @seealso [getMobilityCounts()]
#' @export 
calculatePresenceByCategory <- function(
    reference_df, 
    category_col,
    aggregate_time = FALSE, 
    aggregate_space = FALSE
) {
    message(paste('Computing PRESENCE per',
        category_col, '\nSpace:',
        ifelse(aggregate_space, 'aggregate.', 'disaggregate.'),
        'Time:', 
        ifelse(aggregate_time, 'aggregate.', 'disaggregate.')))

    visitors_df <- getMobilityCounts(
        reference_df,
        counting_unit = "movers",
        group_vars = c(
            getMobilityGroupVars(
                aggregate_time = aggregate_time,
                aggregate_space = FALSE
            ),
            category_col
        )
    )

    if (aggregate_space) {
        result_df <- visitors_df %>%
            conditionalSpatioTemporalGroupBy(aggregate_time, aggregate_space) %>%
            group_by(across(all_of(category_col)), .add = TRUE) %>%
            summarise(
                presence = sum(count) 
            )
    } else {
        result_df <- visitors_df %>%
            conditionalTemporalGroupBy(aggregate_time) %>%
            group_by(across(all_of(category_col)), .add = TRUE) %>%
            summarise(
                presence = sum(count), 
                .groups = "drop"
            )
    }

    if (!aggregate_time & !aggregate_space) {
        complete <- result_df %>% checkTemporalCompleteness(category_col)

        if (!complete) {
            result_df <- completeHourlyData(
                result_df, 
                value_col = "presence", 
                category_col
            )
        }
    }

    return(result_df)

}

# -----------------------------------
# Helpers
# ------------------------------------

#' Group presence data by spatial and temporal dimensions
#'
#' Groups a data frame according to the requested temporal aggregation level.
#' Spatial sectors are always retained.
#'
#' When time is aggregated, records are grouped by spatial sector. Otherwise,
#' they are grouped by spatial sector and hourly interval.
#'
#' @param data Data frame containing presence records.
#' @param aggregate_time Logical. If `TRUE`, groups records by spatial sector
#'   only. Otherwise, also groups by hourly interval.
#'
#' @return A grouped data frame.
#'
#' @keywords internal
conditionalTemporalGroupBy <- function(data, aggregate_time) {
    if (aggregate_time)
        data %>% group_by(destination)
    else data %>% group_by(destination, start, end)
}

#' Group presence data by spatial and temporal dimensions
#'
#' Creates groups according to the requested spatial and temporal
#' aggregation levels.
#'
#' The resulting grouping is:
#' \itemize{
#'   \item Sector and time interval when neither dimension is aggregated.
#'   \item Sector when time is aggregated.
#'   \item Time interval when space is aggregated.
#'   \item No grouping when both dimensions are aggregated.
#' }
#'
#' @param data Data frame containing presence records.
#' @param aggregate_time Logical. If `TRUE`, removes the temporal dimension
#'   from the grouping.
#' @param aggregate_space Logical. If `TRUE`, removes the spatial dimension
#'   from the grouping.
#'
#' @return A grouped or ungrouped data frame, depending on the requested
#'   aggregation levels.
#'
#' @keywords internal
conditionalSpatioTemporalGroupBy <- function(data, 
    aggregate_time = FALSE, aggregate_space = FALSE
) {
    if (aggregate_time & !aggregate_space) {
        return(data %>% group_by(destination))

    } else if (aggregate_space & !aggregate_time) {
        return(data %>% group_by(start, end))

    } else if (!aggregate_space & !aggregate_time) {
        return(data %>% group_by(destination, start, end))
    }

    # Both space and time are aggregated
    data %>% ungroup()
}

#' Check the temporal completeness of presence data
#'
#' Checks whether all expected hourly intervals are represented for each
#' combination of spatial sector and, optionally, category.
#'
#' The expected intervals are defined by the `expected_hours` argument.
#' The check considers only sectors and categories already present in the
#' input data.
#'
#' @param data Data frame containing hourly presence records.
#' @param category_col Optional character string specifying a category column.
#' @param sector_col Character string specifying the spatial sector column.
#' @param expected_hours Numeric vector containing the expected hourly
#'   interval start values. Defaults to hours 4 through 27, covering the
#'   24-hour survey day from 04:00 to 28:00.
#'
#' @return A logical value: `TRUE` if all expected intervals are present for
#'   every observed sector/category combination, and `FALSE` otherwise.
#'
#' @keywords internal
checkTemporalCompleteness <- function(
    data,
    category_col = NULL,
    sector_col = "destination",
    expected_hours = 4:27
) {
    group_cols <- c(sector_col, category_col)

    expected <- data %>%
        distinct(across(all_of(group_cols))) %>%
        tidyr::crossing(start = expected_hours)

    missing <- expected %>%
        dplyr::anti_join(
            data %>% distinct(across(all_of(c(group_cols, "start")))),
            by = c(group_cols, "start")
        )

    nrow(missing) == 0
}

#' Complete hourly presence data
#'
#' Adds missing expected hourly intervals for each observed combination of
#' spatial sector and, optionally, category.
#'
#' Missing values in the specified indicator column are replaced with zero.
#' The end of each hourly interval is set to one hour after its start.
#'
#' Only combinations of sectors and categories already present in the input
#' data are completed.
#'
#' @param data Data frame containing hourly presence records.
#' @param value_col Character string specifying the indicator column in which
#'   missing values should be replaced with zero.
#' @param category_col Optional character string specifying a category column.
#' @param sector_col Character string specifying the spatial sector column.
#' @param expected_hours Numeric vector containing the expected hourly
#'   interval start values. Defaults to hours 4 through 27, covering the
#'   24-hour survey day from 04:00 to 28:00.
#'
#' @return A data frame containing the completed hourly intervals.
#'
#' @keywords internal
completeHourlyData <- function(
    data,
    value_col,
    category_col = NULL,
    sector_col = "destination",
    expected_hours = 4:27
) {
    group_cols <- c(sector_col, category_col)

    data %>%
        tidyr::complete(
            nesting(!!!rlang::syms(group_cols)),
            start = expected_hours,
            fill = setNames(list(0), value_col)
        ) %>%
        mutate(end = pmin(start + 1, SURVEY_DAY_END_HOUR))
}





























