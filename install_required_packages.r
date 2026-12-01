# Configure CRAN mirror
options(repos = c(CRAN = "https://cloud.r-project.org"))

# Load required packages
load_package <- function(pkg) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    cat(sprintf("Installing %s...\n", pkg))
    install.packages(pkg, repos = "https://cloud.r-project.org", quiet = TRUE)
    library(pkg, character.only = TRUE)
  }
}

# Core spatial packages
load_package("sf")           # Modern spatial data (replaces rgeos, rgdal, maptools)
load_package("PBSmapping")
load_package("sp")
load_package("raster")
load_package("lwgeom")

# Data manipulation
load_package("dplyr")        # Note: load before plyr to avoid conflicts
load_package("plyr")         # Loaded after dplyr (legacy, but needed for some functions)
load_package("reshape2")
load_package("data.table")
load_package("tidyverse")

# File I/O
load_package("readxl")
load_package("readr")
load_package("foreign")
load_package("jsonlite")

# Visualization
load_package("ggplot2")
load_package("gridExtra")
load_package("cartography")  # Note: in maintenance mode; consider mapsf
load_package("plotly")
load_package("leaflet")
load_package("scales")
load_package("classInt")
load_package("flows")

# Time and date handling
load_package("chron")

# Utility
load_package("gdata")
load_package("cluster")

# Trajectory mining
load_package("TraMineR")
load_package("TraMineRextras")

# Optional: Set Plotly credentials (consider storing in environment file instead)
# Sys.setenv("plotly_username"="alinemenin")
# Sys.setenv("plotly_api_key"="YOUR_API_KEY")

# Display loaded packages
cat("\n✓ All required packages loaded successfully\n")
