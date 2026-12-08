# Configuring a Household Travel Survey Dataset

This document explains how to configure the `HTSMobilityIndicators` package for a Household Travel Survey (HTS). The Grenoble configuration (`config_grenoble.yaml`) is used as a running example.

To process another survey, create a new YAML configuration file and adapt the dataset metadata, file paths, variable mappings, reference data, and spatial partitions to the new dataset.

## 1. Dataset metadata

```yaml
dataset:
  name: "Grenoble HTS"
  description: "Household Travel Survey - Grenoble metropolitan area"
  area: "grenoble"
```

Describes the dataset being processed.

- `name`: Human-readable dataset name.
- `description`: Short description of the survey.
- `area`: Identifier for the geographical study area. Used to distinguish datasets and associate their configuration with the corresponding territory.

These values should be adapted for each new survey.

## 2. Directory path for generated data

```yaml
data_path: "data"
```

Defines the main directory used by the processing pipeline. The path is relative to the project root.

## 3. Input survey files

```yaml
input_files:
  trips: "data/SPSS/grenoble/deplacement.sav"
  households: "data/SPSS/grenoble/menage.sav"
  persons: "data/SPSS/grenoble/personne.sav"
  legs: "data/SPSS/grenoble/trajet.sav"
```

Specifies the survey files used by the package.

The configuration currently distinguishes four types of input data:

- `trips`: Information about individual trips.
- `households`: Household-level information.
- `persons`: Individual-level information.
- `legs`: Information about the different legs composing a trip.

Each entry specifies the complete file path, relative to the project root. The `paths.input` parameter is retained for compatibility, but input files are configured independently through `input_files`.

When configuring another survey, adapt these paths and ensure that the files contain the information required by the processing pipeline.

## 4. Reference data files

Reference files provide the mappings needed to interpret and transform the original survey codes into standardized values used by the package.

They are configured through the `reference_files` section:

```yaml
reference_files:
  space: "data/config/grenoble/space_ref.csv"
  socio_demographics: "data/config/grenoble/semantic_ref.csv"
  activities: "data/config/grenoble/activity_ref.csv"
  transport_modes: "data/config/grenoble/modes_ref.csv"
```

All paths are relative to the project root.

### 4.1 Socio-demographic, activity and transport mode references

The following reference files use the same CSV structure:

- `socio_demographics`
- `activities`
- `transport_modes`

Each file must contain three columns:

| Column             | Description                                                    |
| ------------------ | -------------------------------------------------------------- |
| `variable`       | Name of the variable to which the mapping applies.             |
| `original_value` | Original value found in the survey data.                       |
| `mapped_value`   | Value assigned to the original value by the reference mapping. |

For example, `semantic_ref.csv`:

```csv
variable,original_value,mapped_value
sex,1,Male
sex,2,Female
occupation,1,Employed
occupation,2,Unemployed
```

The `variable` column identifies which variable is being mapped, allowing several variables to be described in the same reference file.

The `original_value` column contains the codes or values found in the original survey, while `mapped_value` contains the corresponding standardized values used by the package.

The same three-column structure applies to activity and transport mode reference files.

### 4.2 Spatial reference file

The spatial reference file (`space_ref.csv`) follows a different structure.

Each column represents a territorial partition. Column names must correspond to the spatial partition identifiers declared in `spatial_partitions`.

For example:

```yaml
spatial_partitions:
  - "D10"
  - "D30"
  - "DTIR"
```

The corresponding `space_ref.csv` could contain:

| D10 | D30 | DTIR |
| --- | --- | ---- |
| 101 | 10  | 1    |
| 102 | 10  | 1    |
| 201 | 20  | 2    |

Each row represents a spatial unit and its corresponding identifiers at the different territorial levels.

The spatial reference file must contain a column for every partition declared in `spatial_partitions`.

### 4.3 Reference file requirements

The package expects the following formats:

| Reference file       | Required structure                                 |
| -------------------- | -------------------------------------------------- |
| `semantic_ref.csv` | `variable`, `original_value`, `mapped_value` |
| `activity_ref.csv` | `variable`, `original_value`, `mapped_value` |
| `modes_ref.csv`    | `variable`, `original_value`, `mapped_value` |
| `space_ref.csv`    | One column per spatial partition                   |

Column names are fixed and must match the expected format. Reference files should be adapted to this structure before running the processing pipeline.

## 5. Variable mapping

```yaml
variables_mapping:
  pulling_zone: TIRA

  trip_id: DP2
  household_id: MP3
  person_id: PP2

  sample: ECH
  person: P0

  trip_nb: D1
  origin: D3
  destination: D7
  depart_hour: D4A
  depart_min: D4B
  arrival_hour: D8A
  arrival_min: D8B
  depart_purpose: D2
  arrival_purpose: D5

  leg_nb: T1
  transport_mode: T3

  household_weight: COEm
  moving_state: P25
```

The variable mapping establishes the correspondence between the package's internal variable names and the original column names in the survey files.

The left-hand side represents the variable names expected by the package. The right-hand side identifies the corresponding columns in the original survey.

For example:

```yaml
person_id: PP2
```

indicates that the original survey uses `PP2` to identify individuals, while the package refers to this variable internally as `person_id`.

The mapping is organized into logical groups:

- **Identifiers:** trip, household and person identifiers.
- **Sampling:** variables identifying the sample and individual records.
- **Trips:** trip numbering, origin, destination, departure and arrival times, and purposes.
- **Transport legs:** leg numbering and transport mode.
- **Households:** household weighting information.
- **Persons:** individual characteristics, including mobility status.

### 5.1 Socio-demographic variables

```yaml
variables_mapping:
  socio_demographics:
    sex: P2
    age: P4
    occupation: P9
    profession: P11
    work_shift: P9c
    working_hours: P9d
```

This subsection maps the socio-demographic variables used in the analysis.

The internal names provide a common vocabulary for the package, independently of the original variable names used by each survey.

### 5.2 Transport mode usage frequency

```yaml
variables_mapping:
  transport_mode_use_frequency:
    bicycle: P19
    motorbike: P20
    car_driver: P21
    car_passenger: P22
    urban_bus: P23b
    tram: P24
    other_urban_transport: P23c
    coach: P24b
    regional_train: P24c
```

Maps the original survey variables describing the frequency of use of different transport modes.

The available modes and their corresponding source variables may differ between surveys.

## 6. Spatial configuration

### 6.1 Shapefile paths

```yaml
shapefile_paths:
  - "data/map/grenoble/OD_sectors.shp"
  - "data/map/grenoble/DTIR_sectors.shp"
  - "data/map/grenoble/D30_sectors.shp"
  - "data/map/grenoble/D10_sectors.shp"
```

Lists the spatial datasets used to construct the spatial reference data and support spatial indicator calculations.

Each entry points to a shapefile, with its path relative to the project root.

The spatial datasets must be adapted to the geographical partitions available for the new study area.

### 6.2 Spatial partitions

```yaml
spatial_partitions:
  - "D10"
  - "D30"
  - "DTIR"
```

Defines the territorial partitions considered by the processing pipeline.

These identifiers must correspond to the spatial partition names recognized by the package and associated with the configured spatial data.

The list determines which territorial levels are processed.

## 7. Objects to process

```yaml
objects:
  - "trips"
  - "movers"
```

Defines the analytical objects for which indicators are calculated.

In this example:

- `trips`: Indicators calculated using trips as the counting unit.
- `movers`: Indicators calculated using individuals who move as the counting unit.

The available values depend on the analytical capabilities implemented by the package.

## 8. Adapting the configuration to another survey

When configuring a new HTS dataset, the following elements generally need to be reviewed:

| Configuration section  | Adaptation required                                                   |
| ---------------------- | --------------------------------------------------------------------- |
| `dataset`            | Dataset name, description and study area.                             |
| `paths`              | Directory organization, if different.                                 |
| `input_files`        | Paths to the survey files.                                            |
| `reference_files`    | Reference files corresponding to the new survey.                      |
| `variables_mapping`  | Correspondence between original survey columns and package variables. |
| `shapefile_paths`    | Spatial datasets available for the study area.                        |
| `spatial_partitions` | Territorial levels to process.                                        |

The main challenge when reusing the package is usually adapting the variable mappings and reference files, since survey questionnaires, coding schemes and territorial definitions can differ between geographical areas.

The package configuration should therefore be considered a dataset-specific description of the inputs and mappings required by a common processing pipeline.
