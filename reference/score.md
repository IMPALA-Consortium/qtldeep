# Score a fitted model

Predicts with the model and scores the predictions with
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md).
The result holds scores only; the model is not attached. Pass
`predict(x, data)` to plots that show expected values.

## Usage

``` r
score(x, ...)

# S3 method for class 'qtldeep_autoencoder'
score(x, data = NULL, env = parent.frame(), types = NULL, offsets = NULL, ...)
```

## Arguments

- x:

  A fitted model, e.g. from
  [`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md).

- ...:

  Passed to
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md):
  `directions`, `weight`, `standardize` and `method`, e.g.
  `method = quantile_threshold(q = 0.95)`.

- data:

  Data to score; if `NULL`, the model's training data, looked up by name
  in `env` (see
  [hsps_dataref](https://impala-consortium.github.io/qtldeep/reference/hsps_dataref.md)).

- env:

  Environment to look up the training data in.

- types, offsets:

  Optional data types and log offsets, see
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md);
  by default those of the model, so skewed attributes are scored on the
  log scale the model was trained on.

## Value

An `hsps_funnel` or `hsps_ecdf` object, see
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md).
