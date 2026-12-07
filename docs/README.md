# Documentation

This directory contains configuration for automated documentation generation.

## Quick Start

### Generate Documentation

Run roxygen2 and pkgdown locally:

```bash
Rscript generate_docs.r
```

This will:
- Extract roxygen2 comments (`#'`) from R files
- Generate `man/*.Rd` reference files
- Create `NAMESPACE` with function exports
- Build HTML website in `docs/index.html`

### Preview Locally

```bash
open docs/index.html
```

### Deploy to GitHub Pages

```bash
git add man/ NAMESPACE DESCRIPTION _pkgdown.yml .github/
git commit -m "docs: update documentation"
git push origin main
```

The website will auto-deploy to: https://amenin.github.io/HTSMobilityIndicators

## Files

- **DESCRIPTION** – Package metadata for roxygen2
- **_pkgdown.yml** – Website configuration (colors, layout, function organization)
- **generate_docs.r** – Local documentation generator script
- **.github/workflows/pkgdown.yml** – GitHub Actions CI/CD automation

## Writing Documentation

Add roxygen2 comments above your R functions:

```r
#' Load all configured HTS input files
#'
#' Reads all input files specified in the dataset configuration.
#'
#' @param config A configuration list containing an `input_files` section.
#' @return A named list of data frames
#' @export
loadHTSFiles <- function(config) {
  # ...
}
```

### Common Tags

- `@param name` – Document parameter
- `@return` – Document return value
- `@export` – Make function public
- `@examples` – Usage examples
- `@seealso [otherFunction()]` – Related functions
- `@details` – Additional information

## Troubleshooting

### roxygen2/pkgdown not installed

The `generate_docs.r` script will auto-install them if missing.

### Website not building locally

Check YAML syntax in `_pkgdown.yml` and ensure `DESCRIPTION` file is valid.

### GitHub Pages not live

1. Check GitHub repo → Actions tab for workflow errors
2. Verify Settings → Pages shows "Your site is live"
3. Wait 5-10 minutes for first deployment

## Resources

- [roxygen2 documentation](https://roxygen2.r-lib.org/)
- [pkgdown documentation](https://pkgdown.r-lib.org/)
- [R Packages book - Documentation](https://r-pkgs.org/man.html)
