source("install_requirements.r")

source("file_io.r")
source('utils.r')

parser <- setParser('Script to Calculate Mobility indicators')

source("data_processing/prepare_data.r")

source("indicators/indicators.r")

run <- function(config_path) {
    config = setConfig(config_path)

    run_processing(config)

    run_indicators(config)
}

# Main execution
main <- function() {
  args <- parser$parse_args()
  run(args$config)
}

# Run only when explicitly executed as a script
if (sys.nframe() == 0) {
  main()
}