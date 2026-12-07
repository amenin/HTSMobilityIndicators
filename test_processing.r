#source("prepare_data.r")

#run_processing("grenoble", "config_grenoble.yaml")

source('utils.r')

source('config.r')

config = setConfig("config_grenoble.yaml")

# source("preprocessing/spatial_processing.r")

# processSpatialPartitions(config)

# source("preprocessing/dataset_derivation.r")

# deriveCategoriesSequences(config)

source("preprocessing/prepare_data.r")

run_processing("config_grenoble.yaml")
#cleanHTSFiles(config)

# prepareDerivedDatasets(config)