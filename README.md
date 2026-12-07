# HTS Mobility Indicators (Legacy Implementation)

> **Archived software — no longer actively maintained.**
>
> This repository contains the original R implementation of a set of mobility indicators derived from Household Travel Surveys (HTS) (*Enquêtes Ménage Déplacements*). It is preserved for research documentation, reproducibility, and reference to the scientific publications associated with this implementation.

## Overview

This project provides an R-based processing pipeline for computing spatial and temporal mobility indicators from Household Travel Surveys (HTS), following the French survey data model.

The set of scripts processes survey data describing individuals, households, displacements, and transport legs to derive indicators characterizing population presence, mobility patterns, and spatial flows across territorial units.

The implementation was developed in the context of [Aline Menin's doctoral research](https://hal.science/tel-03081054v1) on the spatial and temporal analysis of urban mobility, with particular attention to the use of household travel survey data for characterizing population distribution and mobility beyond residential population statistics.

The pipeline supports:

- Computation of presence, mobility, and flow indicators.
- Spatial aggregation at different territorial scales.
- Temporal aggregation, including hourly indicators.
- Optional segmentation of indicators by socio-demographic classes.
- Classification of activities and transport modes using configurable reference tables.
- Integration of geographic information through territorial shapefiles.

## Research context and publications

These scripts have been used in the context of the following scientific publications:

**[eSTIMe: Towards an All-in-One Geovisualization Environment for Daily Mobility Analysis]**

- Cite as: Aline Menin, Sonia Chardonnel, Paule-Annick Davoine, Luciana Nedel. eSTIMe: Towards an All-in-One Geovisualization Environment for Daily Mobility Analysis. SIBGRAPI Conference on Graphics, Patterns and Images, Oct 2019, Rio de Janeiro, Brazil.
- DOI: [10.1109/SIBGRAPI.2019.00014](https://doi.org/10.1109/SIBGRAPI.2019.00014)

**[Exploring Shifting Densities through a Movement-based Cartographic Interface]**

- Cite as: Aline Menin, Sonia Chardonnel, Luciana Nedel, Paule-Annick Davoine. Exploring Shifting Densities through a Movement-based Cartographic Interface. 10TH INTERNATIONAL CONFERENCE ON GEOGRAPHIC INFORMATION SCIENCE, Aug 2018, Melbourne, Australia. pp.48.
- DOI: [10.4230/LIPIcs.GIScience.2018.48](https://doi.org/10.4230/LIPIcs.GIScience.2018.48)

**[eSTIMe : une approche visuelle, interactive et modulable pour l’analyse multi-points de vue des mobilités quotidiennes]**

- Cite as: Aline Menin, Sonia Chardonnel, Paule-Annick Davoine, Michael Ortega, Etienne Dublé, et al.. eSTIMe : une approche visuelle, interactive et modulable pour l’analyse multi-points de vue des mobilités quotidiennes. Geomatica, 2020.
- DOI: [10.1139/geomat-2020-0006](https://doi.org/10.1139/geomat-2020-0006)

When using these scripts in scientific work, please cite the relevant publications and identify the software version used.

## Indicators and analytical dimensions

The software implements indicators for the analysis of daily urban mobility, based on three complementary objects of interest: **trips and travel flows, territory and population dynamics, and daily trajectories**. Together, they provide complementary perspectives on how people move, use urban spaces, and organize their daily activities.

### 1. Mobility indicators

Mobility indicators characterize the temporal and spatial distribution of trips within an urban area. They describe the intensity and variation of mobility across locations and time periods, considering different transportation modes, trip purposes, and socio-demographic characteristics.

They include mobility rates and the distribution of trips according to thematic attributes, providing insights into when, where, and how people travel.

### 2. Flow indicators

Flow indicators describe exchanges between locations through the aggregation of trips according to their origins and destinations. They characterize the magnitude and direction of movements between territorial units, making it possible to identify spatial relationships and mobility patterns within an urban area.

Flows can be examined according to transportation modes, trip purposes, and temporal variations.

### 3. Presence indicators

Presence indicators characterize the temporal dynamics of population distribution across an urban territory. Rather than considering only where people live, they estimate how many people visit and occupy different locations throughout the day, taking into account their activities and the temporal variation of population presence.

They include population presence, presence by activity, activity shares, presence density, presence fluctuation, fluctuation rates, and location attractiveness.

### Daily trajectories and activity patterns

In addition to aggregate indicators, the research framework considers individual daily trajectories, represented as space-time sequences of activities and movements. Each trajectory describes the places visited, the time spent at each location, the activities performed, and the transportation modes used between locations.

Daily trajectories can be analyzed through activity programs and typologies that group individuals according to similarities in their daily schedules. These typologies provide a complementary perspective for understanding the behavioral patterns underlying aggregate mobility and presence indicators.

### Analytical dimensions

The indicators can be explored across multiple spatial and temporal granularities and thematic attributes, including:

- **Space:** territorial partitions at different geographical scales.
- **Time:** daily and sub-daily temporal intervals.
- **Theme:** transportation modes, trip purposes, and activities.
- **Population:** demographic and socio-economic characteristics of individuals, including groups derived from activity-pattern typologies.

## Input data

The pipeline relies on four main tables extracted from a French Household Travel Survey:

| Dataset         | Description                    |
| --------------- | ------------------------------ |
| `personne`    | Individual-level information   |
| `menage`      | Household-level information    |
| `deplacement` | Displacement-level information |
| `trajet`      | Transport-leg information      |

The original implementation expects the survey tables in SPSS format (`.sav`).

For a detailed description of the input datasets, data structures, and variables used by this implementation, see the [Data Description](docs/data-description.md)

### Reference data

Several reference files are required to harmonize survey variables and support the computation of indicators.

| File                     | Purpose                                                                                  |
| ------------------------ | ---------------------------------------------------------------------------------------- |
| `variables_ref.csv`    | Mapping between survey-specific variable names and the variables expected by the scripts |
| `semantic_ref.csv`     | Semantic description of categorical survey variables                                     |
| `activity_ref.csv`     | Mapping of reported activities to standardized activity categories                       |
| `modes_ref.csv`        | Mapping of transport modes to standardized categories                                    |
| `partitions` reference | Territorial codes and their associated spatial partitions                                |
| Geographic shapefiles    | Spatial representation of territorial units                                              |

The reference files are converted into RDS files before being used by the processing pipeline.

The exact variable mappings and geographic reference data depend on the survey and study area.

## Processing workflow

The processing pipeline consists of the following stages:

1. **Prepare reference data**

   Configure the reference tables and convert CSV files into RDS format using `csv_to_rds.r`.
2. **Prepare geographic data**

   Process the geographic shapefiles and territorial partitions using `prepare_shapefile.r`.
3. **Classify trajectories**

   Classify activity and mobility sequences using the scripts available in the `traminer/` directory.
4. **Prepare survey data**

   Run `prepare_data.r` to process the original survey tables and generate the intermediate datasets required for indicator computation.
5. **Compute indicators**

   Run `indicators.r` to generate the requested indicator families (`presence`, `mobility`, or `flows`).

The main scripts are:

| Script                  | Purpose                                                                     |
| ----------------------- | --------------------------------------------------------------------------- |
| `bind_ori_files.r`    | Combine survey files when the original data are split into multiple subsets |
| `csv_to_rds.r`        | Convert reference CSV files into RDS format                                 |
| `prepare_shapefile.r` | Prepare geographic reference data                                           |
| `prepare_data.r`      | Prepare and transform the survey data                                       |
| `indicators.r`        | Main entry point for indicator computation                                  |
| `presence.r`          | Compute presence indicators                                                 |
| `mobility.r`          | Compute mobility indicators                                                 |
| `flows.r`             | Compute spatial flow indicators                                             |
| `utils.r`             | Shared utility functions                                                    |

Additional scripts support data loading, geographic transformations, and intermediate processing.

## Software requirements

The implementation is written in R.

Required R packages are listed in `packages.r` and include packages for:

- Data manipulation and transformation.
- Spatial data processing.
- Mobility sequence analysis.
- Flow computation.
- Input/output and serialization.

## Data availability

The Household Travel Survey datasets used in the research are subject to their respective access and usage conditions.

**No original survey data are distributed in this repository.**

To reproduce the computations, users must obtain the relevant survey datasets and geographic reference data from their respective providers.

## Archival status and maintenance

This repository preserves the original implementation of the mobility indicator processing pipeline.

The code is no longer actively maintained. It is retained for:

- Reproducibility of previously published research.
- Inspection of the original indicator computation methods.
- Historical reference and comparison with subsequent implementations.

For research results produced with the original implementation, users should refer to the archived version of the code rather than assume that results from subsequent implementations are necessarily identical.

## License

This software is distributed under the Apache License 2.0. See [LICENSE](LICENSE) for details.

## Contact

**Aline Menin**
Associate Professor at Université Côte d'Azur / Inria
Email : [aline.menin@inria.fr](mailto:aline.menin@inria.fr)

> **Note:** This legacy implementation was developed between 2017 and 2020 as part of Aline Menin's PhD research at Université Grenoble Alpes. Her doctoral work was funded by Grenoble INP and supervised by Paule-Annick Davoine, Sonia Chardonnel, and Luciana Nedel.