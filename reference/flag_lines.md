# Patient lines coloured by flag, flagged lines on top

Patient lines coloured by flag, flagged lines on top

## Usage

``` r
flag_lines(df, ...)
```

## Arguments

- df:

  Data with `patient_id` and factor `flag`.

- ...:

  Passed to
  [`ggplot2::geom_line()`](https://ggplot2.tidyverse.org/reference/geom_path.html).

## Value

A list of two line layers.
