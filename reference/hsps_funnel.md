# Funnel scoring of hsps residuals

Funnel scoring of hsps residuals

## Usage

``` r
hsps_funnel(
  base,
  thresholds = c(-3, -2, 2, 3),
  exposure = c("visits", "patients"),
  transform = c("log1p", "log", "none")
)
```

## Arguments

- base:

  Output of
  [`hsps_base()`](https://impala-consortium.github.io/qtldeep/reference/hsps_base.md).

- thresholds, exposure, transform:

  See `...` in
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md).

## Value

An `hsps_funnel` object.
