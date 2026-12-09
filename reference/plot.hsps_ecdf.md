# Plot empirical quantile site scores

Dot chart of the site deviation scores, sorted, with flagged sites
highlighted and the threshold `alpha` as a dashed line.

## Usage

``` r
# S3 method for class 'hsps_ecdf'
plot(x, ...)
```

## Arguments

- x:

  An `hsps_ecdf` object from
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
  or
  [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
  with `method = quantile_threshold()`.

- ...:

  Unused.

## Value

A `ggplot` object.
