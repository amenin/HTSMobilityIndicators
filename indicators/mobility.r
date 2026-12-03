source("indicators/indicator_calculator_helpers.r")


#' Calculate mobility indicators
#'
#' Computes mobility rates and attribute shares for the specified counting
#' units (e.g. trips or movers). Attribute shares are calculated for activity
#' categories and transport modes, using all combinations of spatial and
#' temporal aggregation. Mobility rates are calculated with time disaggregated,
#' either per destination sector or for the whole spatial area.
#'
#' @param hourly_flows_df Data frame containing hourly origin-destination flows.
#' @param objects Character vector specifying the counting units to process.
#'
#' @return A data frame combining all calculated indicators, with their
#'   metadata and values in a common `value` column.

calculateMobilityIndicators <- function(hourly_flows_df, objects) {

    results <- list()
    for (counting_unit in objects) {
        object_results <- list(
            # Mobility rate: trips
            calculateMobilityRate(hourly_flows_df, counting_unit) %>%
                addIndicatorMetadata(FALSE, FALSE, counting_unit),

            calculateMobilityRate(hourly_flows_df, counting_unit,
                                  aggregate_space = TRUE) %>%
                addIndicatorMetadata(FALSE, TRUE, counting_unit),

            # Attribute share: activity, trips
            calculateAttributeShare(hourly_flows_df, "activity", counting_unit) %>%
                addIndicatorMetadata(FALSE, FALSE, counting_unit),

            calculateAttributeShare(hourly_flows_df, "activity", counting_unit,
                                    aggregate_time = TRUE) %>%
                addIndicatorMetadata(TRUE, FALSE, counting_unit),

            calculateAttributeShare(hourly_flows_df, "activity", counting_unit,
                                    aggregate_space = TRUE) %>%
                addIndicatorMetadata(FALSE, TRUE, counting_unit),

            calculateAttributeShare(hourly_flows_df, "activity", counting_unit,
                                    aggregate_time = TRUE, aggregate_space = TRUE) %>%
                addIndicatorMetadata(TRUE, TRUE, counting_unit),

            # Attribute share: transport mode, trips
            calculateAttributeShare(hourly_flows_df, "transport_mode", counting_unit) %>%
                addIndicatorMetadata(FALSE, FALSE, counting_unit),

            calculateAttributeShare(hourly_flows_df, "transport_mode", counting_unit,
                                    aggregate_time = TRUE) %>%
                addIndicatorMetadata(TRUE, FALSE, counting_unit),

            calculateAttributeShare(hourly_flows_df, "transport_mode", counting_unit,
                                    aggregate_space = TRUE) %>%
                addIndicatorMetadata(FALSE, TRUE, counting_unit),

            calculateAttributeShare(hourly_flows_df, "transport_mode", counting_unit,
                                    aggregate_time = TRUE,
                                    aggregate_space = TRUE) %>%
                addIndicatorMetadata(TRUE, TRUE, counting_unit)
        )

        results <- c(results,  object_results)
    }
    
    bind_rows(results) %>%
        pivot_longer(
            cols = c(mobility_rate, attribute_share),
            names_to = "indicator_type",
            values_to = "value",
            values_drop_na = TRUE
        ) %>%
        mutate(
            category = coalesce(activity, transport_mode)
        ) %>%
        select(-activity, -transport_mode)

}



#' Calculate hourly mobility rate
#'
#' Computes the share of the daily weighted count occurring in each time
#' interval. The denominator is the total daily count, calculated separately
#' for each destination sector or across the whole spatial area when
#' `aggregate_space = TRUE`.
#'
#' @param hourly_flows_df Data frame containing hourly origin-destination flows.
#' @param counting_unit Counting unit: `"trips"` or `"movers"`.
#' @param aggregate_time Logical; whether to aggregate over time.
#' @param aggregate_space Logical; whether to aggregate over spatial units.
#'
#' @return A data frame containing the mobility rate for each time interval
#'   and spatial unit, as applicable.


calculateMobilityRate <- function(
    hourly_flows_df,
    counting_unit = "trips",
    aggregate_time = FALSE,
    aggregate_space = FALSE
) {
    message(
        "Computing MOBILITY RATE. Counting unit: ", counting_unit,
        ". Space: ", ifelse(aggregate_space, "aggregate.", "disaggregate."),
        " Time: ", ifelse(aggregate_time, "aggregate.", "disaggregate.")
    )

    group_vars <- getMobilityGroupVars(aggregate_time, aggregate_space)

    counts_df <- getMobilityCounts(
        hourly_flows_df, 
        counting_unit, 
        group_vars
    )


    # The denominator is the total daily count for each spatial unit.
    if (!aggregate_space) {
        result_df <- counts_df %>%
            group_by(destination_sector) %>%
            mutate(
                daily_total = sum(count),
                mobility_rate = ifelse(
                    daily_total > 0, count / daily_total, NA_real_
                )
            ) %>%
            ungroup() %>%
            select(-daily_total)
    } else {
        daily_total <- sum(counts_df$count)

        result_df <- counts_df %>%
            mutate(
                mobility_rate = ifelse(
                    daily_total > 0, count / daily_total, NA_real_
                )
            )
    }

    result_df %>% select(-count)
}



#' Calculate attribute share
#'
#' Computes the share of each attribute category (e.g. activity or transport
#' mode) within the total weighted count for the corresponding spatial and
#' temporal context. The denominator is calculated using the same counting
#' unit and aggregation settings as the category-specific counts.
#'
#' @param hourly_flows_df Data frame containing hourly origin-destination flows.
#' @param category_col Name of the column defining the attribute categories.
#' @param counting_unit Counting unit: `"trips"` or `"movers"`.
#' @param aggregate_time Logical; whether to aggregate over time.
#' @param aggregate_space Logical; whether to aggregate over spatial units.
#'
#' @return A data frame containing the share of each attribute category
#'   within its corresponding spatial and temporal context.


calculateAttributeShare <- function(
    hourly_flows_df,
    category_col,
    counting_unit = "trips",
    aggregate_time = FALSE,
    aggregate_space = FALSE
) {

    message(
        "Computing ATTRIBUTE SHARE per ", category_col,
        ". Counting unit: ", counting_unit,
        ". Space: ", ifelse(aggregate_space, "aggregate.", "disaggregate."),
        " Time: ", ifelse(aggregate_time, "aggregate.", "disaggregate.")
    )

    group_vars <- getMobilityGroupVars(aggregate_time, aggregate_space)

    category_counts <- getMobilityCounts(
        hourly_flows_df,
        counting_unit,
        c(group_vars, category_col)
    )

    total_counts <- getMobilityCounts(
        hourly_flows_df,
        counting_unit,
        group_vars
    )


    # Divide category-specific counts by the total count
    # for the same spatial and temporal context.
    if (length(group_vars) > 0) {
        result_df <- category_counts %>%
            left_join(
                total_counts %>% rename(total = count),
                by = group_vars
            )
    } else {
        result_df <- category_counts %>%
            mutate(total = total_counts$count[[1]])
    }

    result_df %>%
        mutate(
            attribute_share = ifelse(
                total > 0, count / total, NA_real_
            )
        ) %>%
        select(-count, -total) 
}