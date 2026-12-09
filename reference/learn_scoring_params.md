# Learn the scoring parameters

Learn the scoring parameters

## Usage

``` r
learn_scoring_params(obs, pred, directions, weight, standardize)
```

## Arguments

- obs, pred:

  Observed and predicted matrices, skewed attributes on the log scale.

- directions:

  Risk direction per attribute.

- weight:

  Deviation-score weighting.

- standardize:

  Divide by the pooled standard deviation of `obs`.

## Value

A list with `scale` (per-attribute divisor) and `Sigma` (for
`weight = "mahalanobis"`).
