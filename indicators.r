#!/usr/bin/env Rscript

source('utils.r')
source("config.r")

parser <- setParser('Script to Calculate Mobility indicators')

parser$add_argument('-indicator', type = 'character', nargs = '*', default = 'presence', help = 'specifies the view to which compute the indicators', choices = c('presence', 'mobility', 'flows'))
parser$add_argument('-partitions', type = "character", nargs = '*', default = c('DTIR', 'D30', 'D10'), help='available territory partitions')
parser$add_argument('-class', action='store_true', help = 'whether to calculate the indicators per class or not')

loadPackages(c('plyr', 'tidyverse', 'flows', 'jsonlite'))

# Modules of indicators calculations
source("presence_refactored.r")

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

run_indicators <- function(area, config_path) {
  	config <- setConfig(config_path) # Load and validate config
	
	for (partition in config$spatial_partitions) {
		intermediate_data <- readIntermediateFiles(config, partition)
		# reference_data <- readReferenceFiles(config, partition)

		print(paste('Generating presence indicators for', area, 'area'))
		calculatePresenceIndicators(
			intermediate_data$sectors_surface_df,
			intermediate_data$population_df,
			intermediate_data$hourly_activity_df,
			intermediate_data$hourly_trips_df
		)
	}
	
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
