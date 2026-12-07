# Package index

## Configuration

Functions for loading and validating the pipeline configuration.

- [`loadConfig()`](https://amenin.github.io/HTSMobilityIndicators/reference/loadConfig.md)
  : Load an HTS dataset configuration
- [`validateConfig()`](https://amenin.github.io/HTSMobilityIndicators/reference/validateConfig.md)
  : Validate an HTS dataset configuration

## Data Cleaning

Cleaning and standardizing Household Travel Survey data.

- [`cleanHTSFiles()`](https://amenin.github.io/HTSMobilityIndicators/reference/cleanHTSFiles.md)
  : Clean raw HTS datasets
- [`createHouseholdWeightReference()`](https://amenin.github.io/HTSMobilityIndicators/reference/createHouseholdWeightReference.md)
  : Create household expansion-weight reference

## Data Derivation

Deriving hourly records, activity sequences and analytical datasets.

- [`prepareDerivedDatasets()`](https://amenin.github.io/HTSMobilityIndicators/reference/prepareDerivedDatasets.md)
  : Generate derived datasets for indicator calculation
- [`addInitialHomeActivities()`](https://amenin.github.io/HTSMobilityIndicators/reference/addInitialHomeActivities.md)
  : Add initial home-activity records
- [`expandActivitiesToHourlyIntervals()`](https://amenin.github.io/HTSMobilityIndicators/reference/expandActivitiesToHourlyIntervals.md)
  : Expand activities into hourly intervals
- [`expandTripsToHourlyIntervals()`](https://amenin.github.io/HTSMobilityIndicators/reference/expandTripsToHourlyIntervals.md)
  : Prepare trips as hourly intervals
- [`deriveActivitySequences()`](https://amenin.github.io/HTSMobilityIndicators/reference/deriveActivitySequences.md)
  : Derive activity sequences
- [`deriveTransportModeSequences()`](https://amenin.github.io/HTSMobilityIndicators/reference/deriveTransportModeSequences.md)
  : Derive transport-mode sequences
- [`deriveCategoriesSequences()`](https://amenin.github.io/HTSMobilityIndicators/reference/deriveCategoriesSequences.md)
  : Derive combined activity and transport-mode sequences
- [`estimatePopulationBySpatialPartition()`](https://amenin.github.io/HTSMobilityIndicators/reference/estimatePopulationBySpatialPartition.md)
  : Estimate population by spatial partition

## Spatial Processing

Processing territorial partitions, spatial geometries and population
estimates.

- [`processSpatialPartitions()`](https://amenin.github.io/HTSMobilityIndicators/reference/processSpatialPartitions.md)
  : Process all configured spatial partitions
- [`processSpatialPartition()`](https://amenin.github.io/HTSMobilityIndicators/reference/processSpatialPartition.md)
  : Process a spatial partition shapefile
- [`repairSpatialGeometries()`](https://amenin.github.io/HTSMobilityIndicators/reference/repairSpatialGeometries.md)
  : Validate and repair spatial geometries
- [`calculateSpatialAreas()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateSpatialAreas.md)
  : Calculate spatial partition surface areas

## Presence Indicators

Measuring the presence and distribution of people across urban space.

- [`calculatePresenceIndicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculatePresenceIndicators.md)
  : Calculate presence indicators
- [`calculateGeneralPresence()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateGeneralPresence.md)
  : Calculate general presence
- [`calculatePresenceByCategory()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculatePresenceByCategory.md)
  : Calculate presence by category
- [`calculateAttractiveness()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateAttractiveness.md)
  : Calculate the attractiveness indicator
- [`calculateFluctuation()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateFluctuation.md)
  : Calculate the presence fluctuation indicator
- [`calculateDensity()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateDensity.md)
  : Calculate the presence density indicator

## Mobility Indicators

Measuring mobility rates and the distribution of activities and
transport modes.

- [`calculateMobilityIndicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateMobilityIndicators.md)
  : Calculate mobility indicators
- [`calculateMobilityRate()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateMobilityRate.md)
  : Calculate hourly mobility rate
- [`calculateAttributeShare()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateAttributeShare.md)
  : Calculate attribute share

## Origin-Destination Flows

Calculating and representing origin-destination flows and flow matrices.

- [`calculateFlowIndicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateFlowIndicators.md)
  : Calculate all flow indicators
- [`calculateGeneralFlows()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateGeneralFlows.md)
  : Calculate general origin-destination flows
- [`calculateFlowsByCategory()`](https://amenin.github.io/HTSMobilityIndicators/reference/calculateFlowsByCategory.md)
  : Calculate category-specific origin-destination flows
- [`aggregateODFlows()`](https://amenin.github.io/HTSMobilityIndicators/reference/aggregateODFlows.md)
  : Aggregate origin-destination flows
- [`createFlowMatrix()`](https://amenin.github.io/HTSMobilityIndicators/reference/createFlowMatrix.md)
  : Create an origin-destination flow matrix

## Activity Sequences

Classifying individual activity and transport-mode sequences and
describing trajectory profiles.

- [`classifySequences()`](https://amenin.github.io/HTSMobilityIndicators/reference/classifySequences.md)
  : Classify Individual Sequences
- [`performSequenceClustering()`](https://amenin.github.io/HTSMobilityIndicators/reference/performSequenceClustering.md)
  : Perform Sequence Clustering
- [`extractSequenceClasses()`](https://amenin.github.io/HTSMobilityIndicators/reference/extractSequenceClasses.md)
  : Extract Sequence Classes
- [`extractRepresentativeTrajectories()`](https://amenin.github.io/HTSMobilityIndicators/reference/extractRepresentativeTrajectories.md)
  : Extract Representative Trajectories
- [`summariseIndividualsProfiles()`](https://amenin.github.io/HTSMobilityIndicators/reference/summariseIndividualsProfiles.md)
  : Summarise Individual Socio-Demographic Profiles

## Pipeline Execution

Functions orchestrating the data preparation and indicator calculation
workflows.

- [`run_pipeline()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_pipeline.md)
  : Run the HTS mobility indicators pipeline
- [`run_processing()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_processing.md)
  : Run the HTS data preparation pipeline
- [`run_indicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_indicators.md)
  : Run the mobility indicators pipeline
- [`run_presence_indicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_presence_indicators.md)
  : Calculate presence indicators
- [`run_flows_indicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_flows_indicators.md)
  : Calculate flow indicators
- [`run_mobility_indicators()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_mobility_indicators.md)
  : Calculate mobility indicators
- [`run_sequences_classification()`](https://amenin.github.io/HTSMobilityIndicators/reference/run_sequences_classification.md)
  : Run activity sequence classification
