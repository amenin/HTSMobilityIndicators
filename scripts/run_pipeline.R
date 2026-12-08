#!/usr/bin/env Rscript

library(argparse)

pipeline_steps <- c(
    "clean",
    "derive",
    "build_spatial_reference",
    "calculate_presence",
    "calculate_mobility",
    "calculate_flows",
    "classify_sequences"
)

parser <- ArgumentParser(
    description = "Run the HTS Mobility Indicators pipeline"
)

parser$add_argument(
    "-c", "--config",
    required = TRUE,
    help = "Path to the YAML configuration file"
)

parser$add_argument(
    "-s", "--steps",
    nargs = "+",
    choices = pipeline_steps,
    default = NULL,
    help = paste(
        "Pipeline steps to execute.",
        "Available steps:",
        paste(pipeline_steps, collapse = ", "),
        "If omitted, all steps are executed."
    )
)

parser$add_argument(
    "--sample-percentage",
    type = "double",
    default = NULL,
    help = "Optional percentage of individuals to sample for sequence classification (between 0 and 100)."
)

parser$add_argument(
    "--seed",
    type = "integer",
    default = 123,
    help = "Random seed for reproducible sampling (default: 123)."
)

main <- function() {
    args <- parser$parse_args()

    HTSMobilityIndicators::run_pipeline(
        config_path = args$config,
        steps = args$steps,
        sample_percentage = args$sample_percentage,
        seed = args$seed
    )
}

main()