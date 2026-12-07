# Get an output file path

Constructs the full path for an output file and creates its destination
directory if necessary.

## Usage

``` r
getOutputFilePath(config, file_name, output_type = "intermediate")
```

## Arguments

- config:

  A configuration list.

- file_name:

  Character string. Name of the output file.

- output_type:

  Character string specifying the output directory: `intermediate`,
  `output`, or `shape`. Defaults to `intermediate`.

## Value

Character string containing the full output file path.

## Details

The destination directory is constructed using the configured path and
dataset area. Missing directories are created recursively.
