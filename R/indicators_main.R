#' Read intermediate datasets for a spatial partition
#'
#' Loads the intermediate datasets generated during data preparation
#' for a specified spatial partition.
#'
#' @param config Configuration list used to resolve intermediate file paths.
#' @param partition Character string identifying the spatial partition.
#'
#' @return A named list of datasets:
#' \describe{
#'   \item{sectors_surface_df}{Spatial sectors and their surface areas.}
#'   \item{population_df}{Population data.}
#'   \item{hourly_activity_df}{Hourly activity intervals.}
#'   \item{hourly_flows_df}{Hourly origin-destination flows.}
#'   \item{hourly_trips_df}{Hourly trip intervals.}
#' }
#'
#' @seealso [getIntermediateFile()]
#'
#' @keywords internal
readIntermediateFiles <- function(config, partition) {
    list(
		sectors_surface_df = getIntermediateFile(config, paste0(partition, "_sectors_surface.rds")),
        population_df = getIntermediateFile(config, paste0(partition, "_population.rds")),

        hourly_activity_df = getIntermediateFile(config, paste0(partition, "_hourly_activity_intervals.rds")),
        hourly_flows_df = getIntermediateFile(config, paste0(partition, "_hourly_od_flows.rds")),
        hourly_trips_df = getIntermediateFile(config, paste0(partition, "_hourly_trip_intervals.rds"))
    )
}

#' Read and prepare reference datasets
#'
#' Loads the spatial, activity, and transport mode reference datasets
#' specified in the configuration. Converts their code and identifier
#' columns to numeric values.
#'
#' @param config Configuration list containing the reference file paths.
#'
#' @return A named list containing three reference datasets:
#' \describe{
#'   \item{space}{Spatial reference data, with all columns converted to numeric.}
#'   \item{activities}{Activity reference data, with the `code` column converted to numeric.}
#'   \item{transport_modes}{Transport mode reference data, with the `code` column converted to numeric.}
#' }
#'
#' @seealso [loadReferenceFile()]
#'
#' @keywords internal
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

#' Run the mobility indicators pipeline
#'
#' Executes the indicator calculation stages for the configured dataset:
#' presence indicators, flow indicators, mobility indicators, and
#' sequence classification.
#'
#' @param config Configuration list defining the dataset, spatial partitions,
#'   input mappings, and indicator settings.
#'
#' @return No return value. The function executes the indicator
#'   calculations and saves their results to the configured output directory.
#'
#' @seealso [run_presence_indicators()],
#'   [run_flows_indicators()],
#'   [run_mobility_indicators()],
#'   [run_sequences_classification()]
#'
#' @export
run_indicators <- function(config) {
	
	message(paste('Calculating indicators for', config$dataset$name))

	run_presence_indicators(config)

	run_flows_indicators(config)

	run_mobility_indicators(config)

	run_sequences_classification(config)
}

#' Run activity sequence classification
#'
#' Loads the prepared activity sequences and person datasets, samples
#' 10% of the distinct individuals, and classifies their activity
#' sequences using their configured socio-demographic variables.
#'
#' Exports the resulting individual sequences, class demographic profiles,
#' and representative trajectories as CSV files.
#'
#' @param config Configuration list containing the socio-demographic
#'   variable mappings and output paths.
#'
#' @return No return value. Writes the following files to the output directory:
#' \describe{
#'   \item{individual_sequences.csv}{Classified individual sequences.}
#'   \item{class_demographic_profiles.csv}{Demographic profiles of the sequence classes.}
#'   \item{representative_trajectories.csv}{Representative trajectories for the sequence classes.}
#' }
#'
#' @details
#' Sampling is performed using a fixed random seed (`123`) to ensure
#' reproducibility. Classification is delegated to [classifySequences()].
#'
#' @seealso [classifySequences()]
#'
#' @export
run_sequences_classification <- function(
	config, 
	sample_percentage = NULL,
	seed = 123
) {
	sequences_df <- getIntermediateFile(config, "category_sequences.rds")
	persons_df <- getIntermediateFile(config, "persons.rds")

	if (is.null(sequences_df) | is.null(persons_df)) {
		stop("Required file missing. Check the prepare_data.r pipeline.")
	}

	message("\nSequence classification")
	message("-----------------------")

	if (!is.null(sample_percentage)) {

		if (sample_percentage <= 0 || sample_percentage > 100) {
			stop("sample_percentage must be greater than 0 and at most 100.")
		}

		available_individuals <- unique(sequences_df$pcode)

		sample_size <- ceiling(
			length(available_individuals) * sample_percentage / 100
		)

		set.seed(seed)

		sampled_individuals <- sample(
			available_individuals,
			size = sample_size
		)

		sequences_df <- sequences_df %>%
			dplyr::filter(pcode %in% sampled_individuals)

		persons_df <- persons_df %>%
			dplyr::filter(pcode %in% sampled_individuals)

		message(
			"Sequence classification using ",
			sample_percentage, "% of individuals (",
			sample_size, " individuals)."
		)
	}

	results <- classifySequences(
		sequences_df, 
		persons_df, 
		names(config$variables_mapping$socio_demographics)
	)

	readr::write_csv(
		results$sequences,
		getOutputFilePath(config, "individual_sequences.csv", "output")
	)

	readr::write_csv(
		results$class_profiles,
		getOutputFilePath(config, "class_demographic_profiles.csv", "output")
	)

	readr::write_csv(
		results$representative,
		getOutputFilePath(config, "representative_trajectories.csv", "output")
	)
}

#' Calculate presence indicators
#'
#' Calculates presence indicators for each configured spatial partition.
#' Loads the required intermediate datasets, delegates the calculations
#' to [calculatePresenceIndicators()], and combines the results across
#' partitions.
#'
#' @param config Configuration list containing the spatial partitions
#'   and output paths.
#'
#' @return No return value. Saves the combined results as
#'   `presence_indicators.csv` in the configured output directory.
#'
#' @seealso [calculatePresenceIndicators()],
#'   [readIntermediateFiles()]
#'
#' @export
run_presence_indicators <- function(config) {
	presence_results <- list()
	partitions <- getSpatialPartitions(config)
	for (partition in partitions) {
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

#' Calculate flow indicators
#'
#' Calculates flow indicators for each configured spatial partition.
#' Loads the hourly origin-destination flow datasets, delegates the
#' calculations to [calculateFlowIndicators()], and combines the
#' results across partitions.
#'
#' @param config Configuration list containing the spatial partitions
#'   and output paths.
#'
#' @return No return value. Saves the combined flow indicators as
#'   `flows_indicators.json` in the configured output directory.
#'
#' @seealso [calculateFlowIndicators()],
#'   [readIntermediateFiles()],
#'   [saveFlowsAsJson()]
#'
#' @export
run_flows_indicators <- function(config) {
	flows_results <- list()
	partitions <- getSpatialPartitions(config)
	for (partition in partitions) {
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

#' Calculate mobility indicators
#'
#' Calculates mobility indicators for each configured spatial partition.
#' Loads the hourly origin-destination flow datasets, delegates the
#' calculations to [calculateMobilityIndicators()], and combines the
#' results across partitions.
#'
#' @param config Configuration list containing the spatial partitions,
#'   indicator objects, and output paths.
#'
#' @return No return value. Saves the combined mobility indicators as
#'   `mobility_indicators.csv` in the configured output directory.
#'
#' @seealso [calculateMobilityIndicators()],
#'   [readIntermediateFiles()]
#'
#' @export
run_mobility_indicators <- function(config) {
	mobility_results <- list()
	partitions <- getSpatialPartitions(config)
	for (partition in partitions) {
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

