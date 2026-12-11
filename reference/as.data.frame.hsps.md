# Visit-level deviation scores as a data frame

Recomputes the visit deviation scores and per-attribute contributions
from the residuals and parameters stored in an `hsps` object; neither
data nor predictions are needed and nothing is re-learned. With
Mahalanobis weighting, contributions include cross terms and can be
negative; with ECDF `top_k` scoring, `score` is the mean of the largest
contributions, not their sum.

## Usage

``` r
# S3 method for class 'hsps'
as.data.frame(
  x,
  row.names = NULL,
  optional = FALSE,
  ...,
  site_id = NULL,
  patient_id = NULL
)
```

## Arguments

- x:

  An `hsps` object from
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
  or
  [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md).

- row.names, optional:

  Unused; part of the
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
  generic.

- ...:

  Unused.

- site_id, patient_id:

  Optional site or patient identifier(s) to restrict the result to.

## Value

A data frame with one row per visit: `site_id`, `patient_id`, `visit`,
`score`, `n_observed` (number of observed attributes) and per attribute
`contrib_*` and `resid_*` (standardized signed residual; one per level
of a nominal attribute, `resid_<attribute>_<level>`).
