# Visit-level deviation scores from stored residuals

Visit-level deviation scores from stored residuals

## Usage

``` r
score_residuals(residuals, params, directions)
```

## Arguments

- residuals:

  Data frame with `site_id`, `patient_id`, `visit` and the standardized
  signed residuals `resid_*`, one per encoded column.

- params:

  Learned parameters (`Sigma`, `weight`, `columns` and optionally
  `top_k`), see
  [`hsps_base()`](https://impala-consortium.github.io/qtldeep/reference/hsps_base.md).

- directions:

  Risk direction per attribute.

## Value

`residuals` with `score`, `n_observed` and per attribute `contrib_*`
added.
