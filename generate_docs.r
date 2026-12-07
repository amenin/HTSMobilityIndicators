#!/usr/bin/env Rscript

#' Generate Documentation
#'
#' This script generates roxygen2 documentation and creates a pkgdown website.
#' Run this locally before pushing to automatically generate and preview docs.
#'
#' Usage:
#'   Rscript generate_docs.r     # Generate docs and build site
#'   Rscript generate_docs.r --no-site  # Only generate .Rd files, don't build site

cat("HTS Mobility Indicators - Documentation Generator\n")
cat("================================================\n\n")

# Parse arguments
args <- commandArgs(trailingOnly = TRUE)
build_site <- !("--no-site" %in% args)

# Check if roxygen2 and pkgdown are installed
required_packages <- c("roxygen2", "pkgdown")

for (pkg in required_packages) {
  if (!require(pkg, character.only = TRUE, quietly = TRUE)) {
    cat(sprintf("Installing %s...\n", pkg))
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

# Step 1: Generate documentation from roxygen2 comments
cat("Step 1: Generating documentation from roxygen2 comments...\n")
tryCatch({
  roxygen2::roxygenise()
  cat("✓ Documentation generated successfully\n")
  cat("  Generated files:\n")
  cat("  - man/*.Rd (reference documentation)\n")
  cat("  - NAMESPACE (function exports)\n\n")
}, error = function(e) {
  cat("✗ Error generating documentation:\n")
  cat(sprintf("  %s\n", e$message))
  quit(status = 1)
})

# Step 2: Build pkgdown website (optional)
if (build_site) {
  cat("Step 2: Building pkgdown website...\n")
  tryCatch({
    pkgdown::build_site()
    cat("✓ Website built successfully\n")
    cat("  Output directory: docs/\n")
    cat("  View locally: open docs/index.html\n")
    cat("  GitHub Pages URL: https://amenin.github.io/HTSMobilityIndicators\n\n")
  }, error = function(e) {
    cat("✗ Error building website:\n")
    cat(sprintf("  %s\n", e$message))
    cat("  Try running: Rscript generate_docs.r --no-site\n")
    quit(status = 1)
  })
} else {
  cat("Step 2: Skipped (use --no-site to skip)\n\n")
}

cat("================================================\n")
cat("Documentation generation complete!\n")
cat("\nNext steps:\n")
cat("1. Review generated documentation in man/ directory\n")
cat("2. Commit changes: git add man/ NAMESPACE _pkgdown.yml DESCRIPTION\n")
if (build_site) {
  cat("3. GitHub Actions will rebuild docs/ on every push\n")
  cat("4. View online at: https://amenin.github.io/HTSMobilityIndicators\n")
} else {
  cat("3. Commit and push to trigger GitHub Actions documentation build\n")
}
