# Funnel control limits

Limits on the metric scale, `mu + k * sqrt(phi) * sigma / sqrt(n)`, on a
log-spaced exposure grid so curves stay smooth on a log10 axis near
small `n`. As in `{gsm}`, the grid extends one step beyond the observed
exposures (range / 250, or 1 when all exposures are equal), so limits
stay visible when all units have the same exposure.

## Usage

``` r
funnel_limits(params, exposure, thresholds)
```

## Arguments

- params:

  Funnel parameters `mu`, `sigma`, `phi` from
  [`funnel_score()`](https://impala-consortium.github.io/qtldeep/reference/funnel_score.md).

- exposure:

  Observed exposures; the grid spans their range plus one step on each
  side, but not below 1.

- thresholds:

  z-score cut-offs to draw.

## Value

A data frame with `exposure`, `limit` and `threshold`.
