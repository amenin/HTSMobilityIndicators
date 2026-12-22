# HTS Mobility Indicators

An R package for processing Household Travel Survey (HTS) data and generating mobility indicators for spatial and temporal analysis.

**[Interactive documentation](https://amenin.github.io/HTSMobilityIndicators/)** · **[Source code](https://github.com/amenin/HTSMobilityIndicators)**

## Overview

HTS Mobility Indicators transforms household travel survey data into structured datasets and mobility indicators. The pipeline covers:

- **Data preparation:** cleaning, standardization, and derivation of survey variables.
- **Spatial processing:** automatic derivation of the spatial reference from configured shapefiles, calculation of partition areas, and GeoJSON export for visualization.
- **Presence indicators:** analysis of population presence and activity distribution across space and time.
- **Flow indicators:** origin-destination flows and related mobility patterns.
- **Mobility indicators:** analysis of travel behavior.
- **Activity sequences:** classification and analysis of daily activity patterns.

The pipeline is configuration-driven, allowing it to be adapted to different surveys and geographic contexts.

## Repository structure

```text
HTSMobilityIndicators/
├── R/                       # Package source code
├── man/                     # Generated function documentation
├── scripts/                 # Executable scripts
│   └── run_pipeline.R       # Pipeline command-line entry point
├── config/                  # Example YAML configurations
│   ├── config_grenoble_2010.yaml
│   ├── config_grenoble_2020.yaml
│   ├── config_lyon_2015.yaml
│   └── template_config.yaml
├── data/                    # Local input, intermediate and output data
├── docs/                    # Generated pkgdown website
├── renv/                    # Project-local R environment
├── .github/workflows/       # GitHub Actions workflows
├── DESCRIPTION              # Package metadata and dependencies
├── NAMESPACE                # Generated namespace
├── _pkgdown.yml             # Website configuration
├── renv.lock                # Dependency lockfile
├── install_requirements.r   # Environment setup
├── generate_docs.r          # Documentation generation helper
├── DEPENDENCIES.md          # Dependency information
├── LICENSE
└── README.md
```

The `data/` directory is intended for local survey data and generated files; its contents are not distributed with the repository. Spatial references and partition outputs are created by the package pipeline from the configured shapefiles.

## Installation and setup

### Requirements

- R (version specified by the package requirements).
- System build tools when required by package dependencies.

### Initialize the R environment

The project uses **renv** to manage package dependencies.

From the repository root, run:

```bash
Rscript install_requirements.r
```

This initializes the project environment using `renv.lock`.

See [DEPENDENCIES.md](DEPENDENCIES.md) for additional information about dependencies.

### Configure the pipeline

Create or adapt a YAML configuration file using the [configuration guide](CONFIGURATION.md) and [`template_config.yaml`](config/template_config.yaml):

```text
config/template_config.yaml
```

The configuration describes dataset metadata, input files, reference files, variable mappings and formats, spatial layers and their hierarchy, and output paths. Input files can be CSV, SPSS, RDS, or Excel (`.xls`/`.xlsx`); Excel inputs use the first worksheet. Reference files must be CSV, and spatial layers must be shapefiles (`.shp`). The package derives the spatial reference and partition area files from the configured layers. It also exports configured indicator partitions as WGS 84 GeoJSON files for web mapping. File names and locations can be customized in the YAML.

The configuration guide covers multiple input files per type, reference file schemas, shared `variable_formats` such as regex extraction and HHMM time conversion, the spatial hierarchy, and the optional `area_crs` setting used for polygon area calculations. Input survey data, reference files, and shapefiles must be provided separately.

See [MODELING_DECISIONS.md](MODELING_DECISIONS.md) for the package-wide choices that shape how indicators are calculated.

### Run the pipeline

The pipeline can be executed from the repository root using:

```bash
Rscript scripts/run_pipeline.R --help
```

Use the command-line options displayed by the script to specify the configuration file, select the pipeline steps to execute, and optionally configure sequence classification sampling.

The main package entry point is:

```r
HTSMobilityIndicators::run_pipeline(
    config_path = "config/config_grenoble_2010.yaml",
    steps = c("clean", "derive", "calculate_presence"),
    sample_percentage = 25,
    seed = 123
)
```

The `run_pipeline()` function loads and validates the configuration before executing the selected steps in their predefined order.

The steps argument allows you to run only part of the pipeline. Available steps are:

- `"clean"`: clean the input HTS data.
- `"derive"`: prepare derived datasets.
- `"build_spatial_reference"`: derive the spatial reference, calculate configured partition areas, and export partition GeoJSON files.
- `"calculate_presence"`: calculate presence indicators.
- `"calculate_mobility"`: calculate mobility indicators.
- `"calculate_flows"`: calculate flow indicators.
- `"classify_sequences"`: classify individual activity sequences.
  If steps is omitted (NULL), all pipeline steps are executed. When a subset is provided, the steps are still executed in their predefined pipeline order, regardless of the order in which they are listed.

The optional sample_percentage argument specifies the percentage of individuals to sample for sequence classification. If omitted (`NULL`), the full dataset is used. The seed argument sets the random seed to ensure reproducible sampling. These two arguments affect only the `"classify_sequences"` step.

## Generating the documentation

The package documentation is generated with **roxygen2**, and the HTML website is built with **pkgdown**.

After modifying function documentation or adding new documented functions, run the following commands from the repository root.

### 1. Generate function documentation

```r
devtools::document()
```

This generates the help files in `man/` and updates `NAMESPACE` based on the roxygen2 comments in `R/`.

Public functions should be marked with `@export`. Internal functions can be documented using `@keywords internal`.

### 2. Build the HTML website

```r
pkgdown::build_site()
```

This generates the complete website in `docs/`, using the configuration in `_pkgdown.yml`.

### 3. Preview the website locally

```r
pkgdown::preview_site()
```

Check the function reference, navigation, and generated pages before publishing.

### 4. Publish the documentation

The website is hosted through GitHub Pages:

[https://amenin.github.io/HTSMobilityIndicators/](https://amenin.github.io/HTSMobilityIndicators/)

After committing and pushing the updated documentation, GitHub Pages or the configured GitHub Actions workflow can publish the website.

**Recommended documentation workflow:**

```r
devtools::document()
pkgdown::build_site()
pkgdown::preview_site()
```

## License

This project is distributed under the Apache License 2.0. See [LICENSE](LICENSE) for details.

## Contributing

Contributions are welcome. When modifying the package:

- Keep implementation code within `R/`.
- Document public functions using roxygen2.
- Update the configuration example when introducing new configuration options.
- Update dependency information when adding package dependencies.
- Regenerate the function documentation and pkgdown website when documentation changes.
