#' Run the HTS mobility indicators pipeline
#'
#' Loads and validates the dataset configuration, then executes the selected
#' pipeline steps in their predefined order. If no steps are specified, all
#' pipeline steps are executed.
#'
#' Sequence classification can optionally be performed on a sample of
#' individuals. The sampling percentage and random seed are passed to the
#' sequence classification step and have no effect on the other steps.
#'
#' @param config_path Path to the YAML configuration file.
#' @param steps Optional character vector specifying the pipeline steps to
#'   execute. Available steps are `"clean"`, `"derive"`,
#'   `"build_spatial_reference"`, `"calculate_presence"`,
#'   `"calculate_mobility"`, `"calculate_flows"`, and
#'   `"classify_sequences"`. Defaults to `NULL`, which executes all steps.
#' @param sample_percentage Optional numeric value specifying the percentage
#'   of individuals to sample for sequence classification. Defaults to
#'   `NULL`, which uses the full dataset.
#' @param seed Integer used to initialize the random number generator for
#'   sequence sampling. Defaults to `123`.
#'
#' @return No return value. Executes the selected pipeline steps and saves
#'   generated datasets and indicators to the configured output directories.
#'
#' @seealso [loadConfig()], [validateConfig()]
#'
#' @export
run_pipeline <- function(
    config_path, 
    steps = NULL,
    # For sequences classification
    sample_percentage = NULL,
    seed = 123
) {

    pipeline_steps <- c(
        "clean",
        "derive",
        "build_spatial_reference",
        "calculate_presence",
        "calculate_mobility",
        "calculate_flows",
        "classify_sequences"
    )

    if (is.null(steps)) {
        steps <- pipeline_steps
    }

    invalid_steps <- setdiff(steps, pipeline_steps)

    if (length(invalid_steps) > 0) {
        stop(
            "Unknown pipeline steps: ",
            paste(invalid_steps, collapse = ", ")
        )
    }

    # Preserve the predefined pipeline order
    steps <- pipeline_steps[pipeline_steps %in% steps]

    config <- loadConfig(config_path)
    validateConfig(config)

    for (step in steps) {
        message("\nRunning pipeline step: ", step)

        switch(
            step,
            clean = cleanHTSFiles(config),
            derive = prepareDerivedDatasets(config),
            build_spatial_reference = processSpatialPartitions(config),
            calculate_presence = run_presence_indicators(config),
            calculate_mobility = run_mobility_indicators(config),
            calculate_flows = run_flows_indicators(config),
            classify_sequences = run_sequences_classification(config, sample_percentage, seed)
        )
    }
}