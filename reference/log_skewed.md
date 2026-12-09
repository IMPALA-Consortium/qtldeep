# Log scale for positive skewed attributes

Transforms observations and predictions of `"skewed"` attributes with
`log(x + offset)`, so their residuals are log ratios. See ADR-0013.

## Usage

``` r
log_skewed(obs, pred, types = NULL, offsets = NULL)
```

## Arguments

- obs, pred:

  Observed and predicted matrices on the data scale.

- types:

  Named data types, `"continuous"` or `"skewed"`; attributes not named
  are continuous.

- offsets:

  Named offsets of skewed attributes; skewed attributes not named get
  half their smallest positive observed value.

## Value

A list with the transformed `obs` and `pred`, the data `types` of all
attributes and the `offset` of each skewed attribute.
