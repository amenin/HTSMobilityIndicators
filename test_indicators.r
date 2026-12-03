source("indicators/indicators.r")

# run_indicators("grenoble", "config_grenoble.yaml")
config <- setConfig("config_grenoble.yaml")

run_sequences_classification(config)


#run_flows_indicators(config)

#run_mobility_indicators(config)

# files <- readIntermediateFiles(config, "D10")

# temp <- files$hourly_flows_df %>%
#     group_by(destination_sector, start, end) %>%
#     summarise(
#         rows = n(),
#         distinct_trips = n_distinct(
#             paste(pcode, trip_number)
#         ),
#         distinct_movers = n_distinct(pcode),
#         weighted_count = sum(coem, na.rm = TRUE),
#         .groups = "drop"
#     ) %>%
#     arrange(start)
# View(temp)