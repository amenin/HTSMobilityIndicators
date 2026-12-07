# Get the path to a reference file

Retrieves the configured path to a reference file and checks that the
file exists.

## Usage

``` r
getReferenceFilePath(config, ref_type)
```

## Arguments

- config:

  A configuration list.

- ref_type:

  Character string identifying the reference file type, such as `space`,
  `semantic`, `activities`, or `modes`.

## Value

Character string containing the path to the reference file.

## Details

Reference file paths are interpreted relative to the project root. The
function stops if the requested reference type is not configured or if
the file cannot be found.
