#' Calculate all flow indicators
#'
#' Computes general flows and category-specific flows (by activity and
#' transport mode), using both hourly and daily temporal aggregation.
#'
#' @param hourly_trips_df A data frame containing hourly trip records, including
#'   person identifiers, trip information, origin and destination sectors,
#'   survey weights, activities and transport modes.
#'
#' @return A data frame combining all flow results. Each row represents a
#'   temporal aggregation and, when applicable, a category. Flow matrices are
#'   stored in a list-column.
#'
#' @seealso [calculateGeneralFlows()], [calculateFlowsByCategory()]
#' @export 
calculateFlowIndicators <- function(hourly_trips_df) {

    results <- c(
        calculateGeneralFlows(
            hourly_trips_df,
            aggregate_time = FALSE
        ),

        calculateGeneralFlows(
            hourly_trips_df,
            aggregate_time = TRUE
        ),

        calculateFlowsByCategory(
            hourly_trips_df,
            category_col = "activity",
            multi_value = "multipurpose",
            aggregate_time = FALSE
        ),

        calculateFlowsByCategory(
            hourly_trips_df,
            category_col = "activity",
            multi_value = "multipurpose",
            aggregate_time = TRUE
        ),

        calculateFlowsByCategory(
            hourly_trips_df,
            category_col = "transport_mode",
            multi_value = "multimodal",
            aggregate_time = FALSE
        ),

        calculateFlowsByCategory(
            hourly_trips_df,
            category_col = "transport_mode",
            multi_value = "multimodal",
            aggregate_time = TRUE
        )
    )

    dplyr::bind_rows(results)
}

#' Add records for trips with multiple categories
#'
#' Identifies trips associated with more than one distinct category and adds
#' an additional record for each such trip, using the specified multi-category
#' value. Original category records are retained.
#'
#' @param data A data frame containing hourly trip records.
#' @param category_col The name of the column containing the categories to
#'   examine (e.g. `"activity"` or `"transport_mode"`).
#' @param multi_value The category value assigned to trips associated with
#'   multiple distinct categories (e.g. `"multipurpose"` or `"multimodal"`).
#'
#' @return A data frame containing the original records and the additional
#'   multi-category records.
#' @keywords internal
addMultiCategoryRecords <- function(data, category_col, multi_value) {

    trip_keys <- c("pcode", "trip_nb", "start", "end")

    multi_trips <- data %>%
        group_by(across(all_of(trip_keys))) %>%
        summarise(
            n_categories = n_distinct(.data[[category_col]], na.rm = TRUE),
            .groups = "drop"
        ) %>%
        filter(n_categories > 1) %>%
        select(all_of(trip_keys))

    multi_records <- data %>%
        semi_join(multi_trips, by = trip_keys) %>%
        distinct(
            across(all_of(c(
                trip_keys, "household_weight", "origin", "destination"
            )))
        ) %>%
        mutate(!!category_col := multi_value)

    bind_rows(data, multi_records)
}

#' Aggregate origin-destination flows
#'
#' Aggregates survey weights to calculate flows between origin and destination
#' sectors. Optionally, flows can be grouped by category and/or aggregated
#' across the entire day.
#'
#' @param data A data frame containing hourly trip records, including origin
#'   and destination sectors, survey weights, and temporal information.
#' @param category_col Optional name of the column used to group flows by
#'   category. Defaults to `NULL`, meaning that flows are not split by category.
#' @param aggregate_time Logical. If `TRUE`, aggregates flows across all
#'   time intervals. If `FALSE`, preserves the hourly intervals.
#'
#' @return A data frame containing aggregated flows, with origin sector,
#'   destination sector, flow value, and, when applicable, temporal and
#'   category information.
#' @export
aggregateODFlows <- function(
    data,
    category_col = NULL,
    aggregate_time = FALSE
) {

    group_cols <- c("origin", "destination")

    if (!aggregate_time) {
        group_cols <- c(group_cols, "start", "end")
    }

    if (!is.null(category_col)) {
        group_cols <- c(group_cols, category_col)
    }

    data %>%
        group_by(across(all_of(group_cols))) %>%
        summarise(
            flow = sum(household_weight, na.rm = TRUE),
            .groups = "drop"
        )
}

#' Create an origin-destination flow matrix
#'
#' Converts aggregated origin-destination flows into a square matrix.
#' Rows represent origin sectors, columns represent destination sectors,
#' and cell values represent the corresponding flow weights. Missing
#' origin-destination pairs are assigned a value of zero.
#'
#' @param od_flows_df A data frame containing aggregated origin-destination
#'   flows, with `origin`, `destination`, and `flow` columns.
#'
#' @return A square numeric matrix representing the origin-destination flows.
#' @export
createFlowMatrix <- function(od_flows_df) {

    matrix_data <- od_flows_df %>%
        transmute(
            origin = as.character(origin),
            destination = as.character(destination),
            flow = as.numeric(flow)
        ) %>%
        group_by(origin, destination) %>%
        summarise(flow = sum(flow), .groups = "drop")

    sectors <- unique(c(
        matrix_data$origin,
        matrix_data$destination
    ))

    flow_matrix <- matrix(
        0,
        nrow = length(sectors),
        ncol = length(sectors),
        dimnames = list(sectors, sectors)
    )

    flow_matrix[
        cbind(
            match(matrix_data$origin, sectors),
            match(matrix_data$destination, sectors)
        )
    ] <- matrix_data$flow

    return(flow_matrix)
}

#' Calculate general origin-destination flows
#'
#' Computes origin-destination flow matrices without distinguishing between
#' activities or transport modes. Matrices can be calculated separately for
#' each hourly interval or aggregated across the entire day.
#'
#' @param hourly_trips_df A data frame containing hourly trip records, including
#'   origin and destination sectors and survey weights.
#' @param aggregate_time Logical. If `TRUE`, calculates one matrix aggregating
#'   all time intervals. If `FALSE`, calculates one matrix per hourly interval.
#'
#' @return A list of data frames containing flow matrices and their temporal
#'   aggregation information. Each matrix is stored in a list-column.
#'
#' @seealso [aggregateODFlows()], [createFlowMatrix()]
#' @export 
calculateGeneralFlows <- function(
    hourly_trips_df,
    aggregate_time = FALSE
) {

    message(
        "Computing general flows. Aggregate time: ",
        aggregate_time
    )

    od_flows_df <- aggregateODFlows(
        hourly_trips_df,
        aggregate_time = aggregate_time
    )

    if (aggregate_time) {
        flow_matrix <- createFlowMatrix(od_flows_df)

        return(list(tibble(
            aggregate_time = TRUE,
            matrix = list(flow_matrix)
        )))
    }

    groups <- od_flows_df %>%
        group_by(start, end) %>%
        group_split()

    group_keys <- od_flows_df %>%
        group_by(start, end) %>%
        group_keys()

    purrr::map2(groups, seq_along(groups), function(group, i) {
        flow_matrix <- createFlowMatrix(group)

        tibble(
            start = as.numeric(group_keys$start[i]),
            end = as.numeric(group_keys$end[i]),
            aggregate_time = FALSE,
            matrix = list(flow_matrix)
        )
    })
}

#' Calculate category-specific origin-destination flows
#'
#' Computes origin-destination flow matrices grouped by a specified category,
#' such as activity or transport mode. Trips associated with multiple distinct
#' categories retain their individual category records and receive an
#' additional record classified using the corresponding multi-category value.
#' Matrices can be calculated separately for each hourly interval or
#' aggregated across the entire day.
#'
#' @param hourly_trips_df A data frame containing hourly trip records, including
#'   origin and destination sectors, survey weights, and category
#'   information.
#' @param category_col The name of the column used to group flows by category
#'   (e.g. `"activity"` or `"transport_mode"`).
#' @param multi_value The category value assigned to trips associated with
#'   multiple distinct categories (e.g. `"multipurpose"` or `"multimodal"`).
#' @param aggregate_time Logical. If `TRUE`, calculates matrices aggregated
#'   across all time intervals. If `FALSE`, calculates matrices separately
#'   for each hourly interval.
#'
#' @return A list of data frames containing category-specific flow matrices,
#'   category information, and temporal aggregation information. Each matrix
#'   is stored in a list-column.
#'
#' @seealso [addMultiCategoryRecords()], [aggregateODFlows()],
#'   [createFlowMatrix()]
#' @export 
calculateFlowsByCategory <- function(
    hourly_trips_df,
    category_col,
    multi_value,
    aggregate_time = FALSE
) {

    message(
        "Computing flows by ", category_col,
        ". Aggregate time: ", aggregate_time
    )

    data <- addMultiCategoryRecords(
        hourly_trips_df,
        category_col = category_col,
        multi_value = multi_value
    )

    od_flows_df <- aggregateODFlows(
        data,
        category_col = category_col,
        aggregate_time = aggregate_time
    )

    group_cols <- category_col

    if (!aggregate_time) {
        group_cols <- c(group_cols, "start", "end")
    }

    groups <- od_flows_df %>%
        group_by(across(all_of(group_cols))) %>%
        group_split()

    group_keys <- od_flows_df %>%
        group_by(across(all_of(group_cols))) %>%
        group_keys()

    purrr::map2(groups, seq_along(groups), function(group, i) {

        flow_matrix <- createFlowMatrix(group)

        tibble(
            start = if (aggregate_time) NA_real_ else as.numeric(group_keys$start[i]),
            end = if (aggregate_time) NA_real_ else as.numeric(group_keys$end[i]),
            category = group_keys[[category_col]][i],
            category_type = category_col,
            aggregate_time = aggregate_time,
            matrix = list(flow_matrix)
        )
    })
}