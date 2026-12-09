# Visit-level deviation scores from stored residuals

Visit-level deviation scores from stored residuals

## Usage

``` r
score_residuals(residuals, params, directions)
```

## Arguments

- residuals:

  Data frame with `site_id`, `patient_id`, `visit` and the standardized
  signed residuals `resid_*`.

- params:

  Learned parameters, see
  [`learn_scoring_params()`](https://impala-consortium.github.io/qtldeep/reference/learn_scoring_params.md),
  plus `weight` and optionally `top_k`.

- directions:

  Risk direction per attribute.

## Value

`residuals` with `score`, `n_observed` and per attribute `contrib_*`
added.
