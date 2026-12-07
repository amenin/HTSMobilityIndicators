# Convert hours and minutes to minutes

Converts hour and minute values into total minutes, capped at the
specified maximum time.

## Usage

``` r
convertToMinutes(hour, minute, max_time = 1740)
```

## Arguments

- hour:

  Numeric vector of hours.

- minute:

  Numeric vector of minutes.

- max_time:

  Maximum allowed time in minutes. Defaults to 1740 (29:00).

## Value

Numeric vector of times expressed in minutes.
