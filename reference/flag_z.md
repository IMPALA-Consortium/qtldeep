# Flag z-scores against fixed thresholds

Flag z-scores against fixed thresholds

## Usage

``` r
flag_z(z, thresholds = c(-3, -2, 2, 3), side = c("two-sided", "under", "over"))
```

## Arguments

- z:

  Numeric vector of z-scores.

- thresholds:

  Increasing numeric vector of length 4: lower red, lower amber, upper
  amber and upper red cut-offs.

- side:

  Which deviations can be flagged: `"two-sided"`, `"under"` (negative
  only) or `"over"` (positive only).

## Value

Integer vector of flags: `-2`/`2` beyond the outer thresholds, `-1`/`1`
beyond the inner thresholds, `0` otherwise.
