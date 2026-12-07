# R Environment & Dependencies

This project uses **renv** for reproducible R environments. All package
versions are pinned in `renv.lock`.

## What is renv?

**renv** is an R package manager that: - **Locks package versions** –
ensures everyone gets exactly the same versions - **Isolates projects**
– each project has its own library, no conflicts - **Builds locally** –
compiles packages for your specific operating system - **Makes results
reproducible** – same code + same packages = same results

## Setup

### First-time setup:

``` bash
Rscript install_requirements.r
```

This command: 1. Installs the renv package (if not present) 2. Reads
`renv.lock` to see what packages and versions are needed 3. Downloads
and builds those packages for your system 4. Creates `renv/library/`
with the installed packages 5. Activates renv for this project

**Expected duration**: 2-10 minutes (network and system-dependent)

### After setup

The renv environment is automatically activated when you work in this
directory. No additional steps needed.

## Understanding renv files

- **`renv.lock`** – Master manifest with all packages and versions.
  **Commit to git.**
- **`renv.activate.R`** – Activation script. Auto-generated, can commit
  but not essential.
- **`renv/library/`** – Downloaded packages. **Never commit**
  (platform-specific binaries).
- **`renv/settings.json`** – Project settings. Can commit.

## Key packages

### Core spatial/data

- **sf** – Modern spatial data handling
- **sp**, **raster** – Legacy spatial support
- **lwgeom** – Geometry operations
- **dplyr** – Data manipulation
- **tidyverse** – Data science toolkit
- **data.table** – Fast data operations

### File I/O

- **haven** – Read SPSS files (via foreign)
- **readr** – CSV/delimited files
- **readxl** – Excel files
- **jsonlite** – JSON I/O
- **yaml** – YAML configuration files

### Visualization

- **ggplot2** – Static plots
- **plotly** – Interactive plots
- **leaflet** – Interactive maps
- **cartography** – Thematic cartography
- **scales** – Scale functions

### Analysis

- **TraMineR**, **TraMineRextras** – Trajectory/sequence mining
- **cluster** – Clustering algorithms
- **chron** – Time/date handling

## Updating dependencies

To add or update packages while maintaining reproducibility:

``` r
# Install new package (automatically uses project library)
install.packages("newpackage")

# Update renv.lock with the new package and its dependencies
renv::snapshot()

# Commit renv.lock to git
# git add renv.lock && git commit -m "deps: add newpackage"
```

Then commit the updated `renv.lock` file to version control.

## Troubleshooting

### Packages fail to install

1.  Ensure build tools are installed (see README Installation & Setup)
2.  Check R version: `R --version` (should be 4.3+)
3.  Try restoring again: `Rscript install_requirements.r`

### Clear and reinstall

``` r
renv::clean()           # Remove old packages
renv::restore(clean = TRUE)  # Fresh install
```

### Check project library

``` r
# Verify renv is active
renv::status()

# See all installed packages
renv::dependencies()
```

## Version guarantee

The `renv.lock` file (5,816+ lines) documents the exact version of every
package. This guarantees: - ✅ Reproducible results - ✅ No unexpected
breaking changes - ✅ Works identically across machines - ✅ Works the
same way in 1 year, 5 years, 10+ years
