#!/usr/bin/env Rscript

source('utils.r')
source("config.r")

parser <- setParser('Script to Calculate Mobility indicators')

parser$add_argument('-indicator', type = 'character', nargs = '*', default = 'presence', help = 'specifies the view to which compute the indicators', choices = c('presence', 'mobility', 'flows'))
parser$add_argument('-partitions', type = "character", nargs = '*', default = c('DTIR', 'D30', 'D10'), help='available territory partitions')
parser$add_argument('-class', action='store_true', help = 'whether to calculate the indicators per class or not')

loadPackages(c('plyr', 'tidyverse', 'flows', 'jsonlite'))

# Modules of indicators calculations
source("indicators/presence.r")
source("indicators/flows.r")
source("indicators/mobility.r")
source("indicators/activity_sequences.r")

# TODO: revise this, these files should be created inside derivation.R
# if (args$class){
#   class_ref <- loadFile(getFilePath(args$rds, 'act_class_ref.rds'))
#   pop_class <- loadFile(getFilePath(args$rds, 'pop_class.rds'))
# }

readIntermediateFiles <- function(config, partition) {
    list(
		sectors_surface_df = getIntermediateFile(config, paste0(partition, "_sectors_surface.rds")),
        population_df = getIntermediateFile(config, paste0(partition, "_population.rds")),
        
		# trips_df = getIntermediateFile(config, "trips_cleaned.rds"),
        # trips_with_home_activity_df = getIntermediateFile(config, "trips_with_home_activity.rds"),
        # trips_with_legs_df = getIntermediateFile(config, "trips_with_legs.rds"),

        hourly_activity_df = getIntermediateFile(config, paste0(partition, "_hourly_activity_intervals.rds")),
        hourly_flows_df = getIntermediateFile(config, paste0(partition, "_hourly_od_flows.rds")),
        hourly_trips_df = getIntermediateFile(config, paste0(partition, "_hourly_trip_intervals.rds"))
    )
}

readReferenceFiles <- function(config) {
    list(
        space = loadReferenceFile(config, "space") %>%
            mutate_all(as.numeric),

        activities = loadReferenceFile(config, "activities") %>%
            mutate(code = as.numeric(code)),

        transport_modes = loadReferenceFile(config, "modes") %>%
            mutate(code = as.numeric(code))
    )
}

run_indicators <- function(config_path) {
  	config <- setConfig(config_path) # Load and validate config
	
	message(paste('Calculating indicators for', config$dataset$name))

	run_presence_indicators(config)

	run_flows_indicators(config)

	run_mobility_indicators(config)

	run_sequences_classification(config)
}

run_sequences_classification <- function(config) {
	sequences_df <- getIntermediateFile(config, "category_sequences.rds")
	persons_df <- getIntermediateFile(config, "persons_weighted.rds")

	if (is.null(sequences_df) | is.null(persons_df)) {
		stop("Required file missing. Check the prepare_data.r pipeline.")
	}

	## Sampling for testing (extract on a test file)
	set.seed(123)

	sample_pcodes <- sequences_df %>%
		ungroup() %>%
		distinct(pcode) %>%
		slice_sample(prop = 0.1)

	sequences_sample <- sequences_df %>%
		semi_join(sample_pcodes, by = "pcode")

	results <- classifySequences(sequences_sample, persons_df)

	readr::write_csv(
		results$sequences,
		getOutputFilePath(config, "individual_sequences.csv", "output")
	)

	readr::write_csv(
		results$class_profiles,
		getOutputFilePath(config, "class_demographic_profiles.csv", "output")
	)
}

run_presence_indicators <- function(config) {
	presence_results <- list()
	for (partition in config$spatial_partitions) {
		intermediate_data <- readIntermediateFiles(config, partition)

		message(paste('Calculating presence indicators for', partition, 'partition...'))

		presence_results[[partition]] <- calculatePresenceIndicators(
			intermediate_data$sectors_surface_df,
			intermediate_data$population_df,
			intermediate_data$hourly_activity_df,
			intermediate_data$hourly_trips_df
		) %>%
		mutate(partition = partition)
	}

	presence_df <- dplyr::bind_rows(presence_results)

	readr::write_csv(
		presence_df,
		getOutputFilePath(config, "presence_indicators.csv", "output")
	)
}

run_flows_indicators <- function(config) {
	flows_results <- list()
	for (partition in config$spatial_partitions) {
		intermediate_data <- readIntermediateFiles(config, partition)

		message(paste('Calculating flow indicators for', partition, 'partition...'))

		flows_results[[partition]] <- calculateFlowIndicators(
			intermediate_data$hourly_flows_df
		) %>%
		mutate(partition = partition)
	}

	flows_df <- dplyr::bind_rows(flows_results)

    saveFlowsAsJson(flows_df, config)
}

run_mobility_indicators <- function(config) {
	mobility_results <- list()
	for (partition in config$spatial_partitions) {
		intermediate_data <- readIntermediateFiles(config, partition)

		message(paste('Calculating mobility indicators for', partition, 'partition...'))

		mobility_results[[partition]] <- calculateMobilityIndicators(
			intermediate_data$hourly_flows_df,
			config$objects
		) %>%
		mutate(partition = partition)
	}

	mobility_df <- dplyr::bind_rows(mobility_results)

	output_file <- getOutputFilePath(
		config,
		"mobility_indicators.csv",
		"output"
	)

	readr::write_csv(mobility_df, output_file)
}


# Main execution
main <- function() {
  args <- parser$parse_args()
  run_processing(args$area, args$config)
}

# Run only when explicitly executed as a script
if (sys.nframe() == 0) {
  main()
}
