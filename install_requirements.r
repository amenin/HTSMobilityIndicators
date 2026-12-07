#!/usr/bin/env Rscript

# Restore reproducible R environment using renv
# This ensures all packages match the versions specified in renv.lock

cat("Restoring R environment from renv.lock...\n")

# Initialize renv if needed
if (!requireNamespace("renv", quietly = TRUE)) {
  cat("Installing renv for the first time...\n")
  install.packages("renv", repos = "https://cloud.r-project.org")
}

# Restore the exact environment from renv.lock
renv::restore(prompt = FALSE)

cat("\n✓ R environment restored successfully\n")
cat("All packages have been installed with their pinned versions from renv.lock\n")

