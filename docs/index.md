# HTS Mobility Indicators

An R-based toolkit for generating comprehensive mobility indicators from
Household Travel Survey (HTS) data, designed for the France model. This
project processes raw SPSS-formatted travel survey data and derives
actionable mobility metrics for urban planning and transportation
analysis.

📚 **[View Interactive
Documentation](https://amenin.github.io/HTSMobilityIndicators)** –
Complete reference for all functions

For information on generating and updating documentation, see
[docs/README.md](https://amenin.github.io/HTSMobilityIndicators/docs/README.md).

## Overview

This system transforms HTS data (trips, households, persons, and travel
legs) into structured mobility indicators, including:

- **Activity sequences** – patterns of activities throughout the day
- **Flows** – origin-destination matrices and travel demand patterns
- **Mobility metrics** – travel distance, duration, frequency, and mode
  choice analysis
- **Presence indicators** – spatial and temporal activity distribution

The toolkit is flexible and configuration-driven, allowing adaptation to
different survey formats and geographic regions.

## Project Structure

    HTSMobilityIndicators/
    ├── data/                       # Input and output directories
    │   ├── SPSS/                   # Raw survey data (SPSS format)
    │   ├── config/                 # Reference data and configuration files
    │   ├── intermediate/           # Processed RDS files
    │   └── output/                 # Final CSV/JSON outputs
    ├── data_processing/            # Data preparation pipelines
    │   ├── prepare_data.r         # Data cleaning and standardization
    │   ├── cleaning.R             # Data quality checks
    │   ├── dataset_derivation.R   # Variable derivation
    │   └── spatial_processing.R   # Geographic analysis
    ├── indicators/                 # Indicator calculation modules
    │   ├── mobility.r             # Travel behavior indicators
    │   ├── activity_sequences.r   # Daily activity patterns
    │   ├── flows.r                # OD matrices and travel flows
    │   ├── presence.r             # Spatial/temporal presence
    │   └── indicator_calculator_helpers.r
    ├── config_grenoble.yaml        # Example configuration (Grenoble survey)
    ├── launch.r                    # Main entry point
    ├── install_requirements.r      # R package dependencies
    └── renv/                       # R environment management

## Installation & Setup

### System Requirements

Before running the pipeline, ensure you have:

- **R 4.3+** – [Download R](https://www.r-project.org/)
- **Build tools** (required for compiling R packages):
  - **macOS**: Xcode Command Line Tools

    ``` bash
    xcode-select --install
    ```

  - **Windows**: [Rtools
    4.0+](https://cran.r-project.org/bin/windows/Rtools/)

  - **Linux**: GCC compiler (usually pre-installed)

    ``` bash
    sudo apt-get install build-essential  # Ubuntu/Debian
    sudo yum install gcc gcc-c++ make     # CentOS/RHEL
    ```

### Initialize R Environment

This project uses **renv** for reproducible environments. All package
versions are pinned in `renv.lock` to ensure consistent results across
machines and over time.

**First-time setup (one command):**

``` bash
Rscript install_requirements.r
```

This will: 1. Download and install the exact R packages specified in
`renv.lock` 2. Create a project-local library in `renv/library/` 3. Take
2-10 minutes depending on internet speed (first-time only)

After setup, `renv/` will be automatically activated whenever you work
in this directory.

> **Note**: The `renv/` folder is not tracked in git; it’s rebuilt on
> each machine. Only `renv.lock` is committed.

### Quick Start

**After completing the setup above:**

1.  **Prepare your configuration** (see [Configuration](#configuration)
    section)

2.  **Prepare reference data files** (see [Quick Start: Reference Data
    Files](#id_3-reference-data-files))

3.  **Run the pipeline**:

    ``` bash
    Rscript launch.r -config your_config.yaml
    ```

For detailed package information, see
[DEPENDENCIES.md](https://amenin.github.io/HTSMobilityIndicators/DEPENDENCIES.md).

------------------------------------------------------------------------

## Quick Start

### 1. Prerequisites

- R 4.3+ with build tools (see [Installation &
  Setup](#installation--setup) above)
- SPSS/SAV data files from HTS survey
- Configuration file and reference data files

### 2. Data Setup

Create a YAML configuration file (see `config_grenoble.yaml` as example)
specifying: - **Paths** – locations of input data, shapefiles, and
output directories - **Input files** – trips, households, persons, and
legs SPSS files - **Reference files** – semantic mappings, activity
categories, transport modes, spatial zones - **Variable mapping** –
column name mappings from raw data to standard schema

### 3. Reference Data Files

Prepare the following CSV files:

- **`space_ref.csv`** – Geographic zone definitions with geometry
- **`semantic_ref.csv`** – Value mappings for demographic variables
  (age, occupation, etc.)
- **`activity_ref.csv`** – Activity classification (home, work,
  shopping, leisure, studying, other)
- **`modes_ref.csv`** – Transport mode classification (car, walk, bike,
  public transit, other)

### 4. Run the Pipeline

``` bash
Rscript launch.r -config config_grenoble.yaml
```

This two-step process runs: 1. **Data Processing** – Cleans,
standardizes, and derives variables from raw HTS 2. **Indicator
Calculation** – Computes mobility metrics based on processed data

> **Note**: All package versions are pinned in `renv.lock` for
> reproducibility. See
> [DEPENDENCIES.md](https://amenin.github.io/HTSMobilityIndicators/DEPENDENCIES.md)
> for more details.

## Indicator Modules

### Mobility (`mobility.r`)

Travel behavior analysis including trip counts, distances, durations,
and mode choice patterns.

### Activity Sequences (`activity_sequences.r`)

Classifies and analyzes daily activity sequences (requires TraMineR
classification). Tracks activity patterns and identifies behavioral
groups.

### Flows (`flows.r`)

Generates origin-destination matrices and flow statistics. Analyzes trip
distribution across geographic zones and time periods.

### Presence (`presence.r`)

Spatial and temporal presence indicators showing where populations spend
time and activity duration by location.

## Configuration

The YAML configuration file defines:

- **Dataset metadata** – survey name, geographic area, description
- **Paths** – directories for input, intermediate, output, shapes,
  traminer data
- **Input files** – full paths to SPSS survey files (trips, households,
  persons, legs)
- **Reference files** – paths to semantic and spatial reference data
- **Variable mapping** – SPSS column names → standard variable names

See `config_grenoble.yaml` for a detailed example.

## Data Format

### Input (SPSS files)

- **trips** (deplacement.sav) – Individual trips with origin,
  destination, purpose, time
- **households** (menage.sav) – Household-level data and weighting
  coefficients
- **persons** (personne.sav) – Individual demographics and attributes
- **legs** (trajet.sav) – Trip legs with transport mode details

### Output (CSV/RDS)

Indicator files are generated in the output directory with aggregated
metrics ready for analysis and visualization.

## Advanced Usage

### Adapting to New Surveys

1.  Update variable mappings in configuration to match your survey’s
    column names
2.  Modify reference files for your geographic region and activity/mode
    categories
3.  Adjust spatial processing for different zone hierarchies

## Requirements

- **R 4.3+**
- **Key packages**: tidyverse, sf, yaml, haven (SPSS reading), TraMineR
  (trajectory analysis), and others
- See `install_requirements.r` for full dependency list

## License

Apache License 2.0 – See
[LICENSE](https://amenin.github.io/HTSMobilityIndicators/LICENSE) file
for details.

## Contributing

Contributions welcome! Please ensure:

- Code follows existing R style conventions
- Configuration changes include example YAML updates
- New indicators include comprehensive documentation
