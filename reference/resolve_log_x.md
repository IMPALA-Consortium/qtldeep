# Resolve the `log_x` argument

Resolve the `log_x` argument

## Usage

``` r
resolve_log_x(log_x, exposure)
```

## Arguments

- log_x:

  `"auto"`, `TRUE` or `FALSE`.

- exposure:

  Exposures on the x axis.

## Value

`TRUE` for a log10 axis; `"auto"` gives `TRUE` when exposure spans at
least one order of magnitude.
