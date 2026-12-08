# Funnel control limits

Limits on the metric scale, `mu + k * sqrt(phi) * sigma / sqrt(n)`, on a
log-spaced exposure grid so curves stay smooth on a log10 axis near
small `n`.

## Usage

``` r
funnel_limits(params, exposure, thresholds)
```

## Arguments

- params:

  Funnel parameters `mu`, `sigma`, `phi` from
  [`funnel_score()`](https://impala-consortium.github.io/qtldeep/reference/funnel_score.md).

- exposure:

  Observed exposures; the grid spans their range.

- thresholds:

  z-score cut-offs to draw.

## Value

A data frame with `exposure`, `limit` and `threshold`.
