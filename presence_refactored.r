calculatePresenceIndicators <- function(
    sectors_surface_df,
    population_df,
    hourly_activities_df,
    hourly_trips_df
) {
  #calculateAttractiveness(population_df, hourly_activities_df)

  #calculateFluctuation(population_df, hourly_activities_df)

  #calculateFluctuation(population_df, hourly_activities_df, aggregate_time=TRUE)

  calculateDensity(sectors_surface_df, hourly_activities_df)
}

getVisitorsPerSector <- function(df) {
    df %>%
        group_by(destination_sector) %>%
        summarise(visitors = sum(coem))
}

getVisitorsPerSectorHourly <- function(df) {
    df %>%
        group_by(destination_sector, start, end) %>%
        summarise(visitors = sum(coem))
}

calculateAttractiveness <- function(
    population_df,
    hourly_activities_df
) {
    message('Computing ATTRACTIVENESS indicator. Space: disaggregate. Time: aggregate.')
    
    total_res <- sum(population_df$population) # the territory's population
    visitors_df <- getVisitorsPerSector(hourly_activities_df)

    total_visitors = sum(visitors_df$visitors)

    data_df <- visitors_df %>%
        left_join(population_df, by = c('destination_sector'='sector')) %>%
        group_by(destination_sector) %>%
        summarise(value = 
            (visitors/population) * (total_res/total_visitors)) %>%
        select(destination_sector, value) %>%
        mutate(indicator_type = 'attractiveness') 

}

calculateFluctuation <- function(
    population_df, 
    hourly_activities_df,
    aggregate_time = FALSE
) {
    message(paste('Computing PRESENCE FLUCTUATION indicator. Space: disaggregate. Time:', ifelse(aggregate_time, 'aggregate.', 'disaggregate.')))

    groupBy <- function(data) {
        if (aggregate_time)
            data %>% group_by(destination_sector)
        else data %>% group_by(destination_sector, start, end)
    }

    visitors_df <- getVisitorsPerSectorHourly(hourly_activities_df)

    fluctuation <- visitors_df %>% 
        left_join(
            population_df,
            by = c("destination_sector" = "sector")
        ) %>%
        groupBy() %>%
        summarise(
            fluctuation = (sum(visitors) - first(population)) /
                        first(population),
            .groups = "drop"
        ) %>%
        mutate(indicator_type = "fluctuation")
}

calculateDensity <- function(
    sectors_surface_df,
    hourly_activities_df,
    aggregate_time = FALSE
) {
    message(paste('Computing PRESENCE DENSITY indicator. Space: disaggregate. Time:', ifelse(aggregate_time, 'aggregate.', 'disaggregate.')))

    visitors_df <- getVisitorsPerSectorHourly(hourly_activities_df)

    groupBy <- function(data) {
        if (aggregate_time)
            data %>% group_by(destination_sector)
        else data %>% group_by(destination_sector, start, end)
    }

    density <- visitors_df %>%
        left_join(sectors_surface_df, by=c("destination_sector"="code")) %>%
        groupBy() %>%
        summarise(
            density = sum(visitors) / sqkm,
            .groups = "drop"
        ) %>%
        mutate(indicator_type = "density")

    View(density)
}

