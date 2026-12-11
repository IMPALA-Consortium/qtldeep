# Standardized signed residuals

- `"sd"`, `"brier"`: `(obs - pred) / s`, with `s` the standard deviation
  of the observed column if `standardize`, else 1;

- `"poisson"`: `(obs - pred) / sqrt(pred)`;

- `"deviance"`:
  `sign(obs - pred) * sqrt(2 * (obs * log(obs / pred) - (obs - pred)))`;

- `"pearson"`: `(obs - pred) / sqrt(pred * (1 - pred))`.

## Usage

``` r
scoring_residuals(obs, pred, settings, columns, standardize)
```

## Arguments

- obs, pred:

  Observed and predicted matrices on the scoring scale, one column per
  encoded column.

- settings:

  Settings of every attribute, see
  [`resolve_settings()`](https://impala-consortium.github.io/qtldeep/reference/resolve_settings.md).

- columns:

  Attribute of every column, see
  [`attribute_columns()`](https://impala-consortium.github.io/qtldeep/reference/attribute_columns.md).

- standardize:

  Divide `"sd"` and `"brier"` residuals by the standard deviation of the
  observed column.

## Value

A list with `residuals`, a matrix like `obs`, and `scale`, the divisor
of every column (1 for the other methods).

## Details

Predicted counts below `1e-6` count as `1e-6`; predicted probabilities
are kept between `1e-6` and `1 - 1e-6`.
