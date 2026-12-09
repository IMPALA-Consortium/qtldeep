# Empirical quantile scoring of hsps residuals (Equations 4-8)

Empirical quantile scoring of hsps residuals (Equations 4-8)

## Usage

``` r
hsps_ecdf(
  base,
  top_k = NULL,
  g1 = c("mean", "median", "sum", "max"),
  g2 = NULL,
  trim = 0.1,
  q = NULL,
  labels = NULL,
  metric = c("f1", "precision", "recall"),
  folds = 5L
)
```

## Arguments

- base:

  Output of
  [`hsps_base()`](https://impala-consortium.github.io/qtldeep/reference/hsps_base.md).

- top_k, g1, g2, trim, q, labels, metric, folds:

  See
  [`quantile_threshold()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md).

## Value

An `hsps_ecdf` object.
