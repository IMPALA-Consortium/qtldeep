# Scoring scale of observations and predictions

Transforms observations and predictions of `"log"` attributes with
`log(x + offset)`, so their residuals are log ratios, and of `"sqrt"`
attributes with `sqrt(x)`. Attributes that must be non-negative are
checked; their predictions below 0 are set to 0 with a warning.

## Usage

``` r
scoring_scale(obs, pred, settings, offsets = NULL)
```

## Arguments

- obs, pred:

  Observed and predicted matrices on the data scale, one column per
  encoded column.

- settings:

  Settings of every attribute, see
  [`resolve_settings()`](https://impala-consortium.github.io/qtldeep/reference/resolve_settings.md).

- offsets:

  Named offsets of log-transformed attributes; those not named get half
  their smallest positive observed value.

## Value

A list with the transformed `obs` and `pred` and the `offset` of each
log-transformed attribute.
