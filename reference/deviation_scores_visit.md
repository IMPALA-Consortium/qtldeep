# Visit-level deviation scores (Equations 1-3)

Computes the direction-masked, weighted deviation score for each visit
from the residuals between observed attribute vectors and their
model-predicted (or autoencoder-reconstructed) counterparts.

## Usage

``` r
deviation_scores_visit(
  obs,
  pred,
  directions = "two-sided",
  weight = c("identity", "mahalanobis"),
  top_k = NULL,
  Sigma = NULL,
  groups = NULL
)
```

## Arguments

- obs:

  Numeric matrix of observed attribute values, one row per visit.

- pred:

  Numeric matrix of predicted/reconstructed values with the same
  dimensions as `obs`.

- directions:

  Character vector of per-attribute risk directions; each element is
  `"two-sided"`, `"under"` (keep negative residuals only) or `"over"`
  (keep positive residuals only). Recycled to `ncol(obs)`.

- weight:

  Weighting scheme for the quadratic form `r' W r`: `"identity"`
  (unweighted, `W = I`) or `"mahalanobis"` (`W = Sigma^-1`). Mahalanobis
  weighting up-weights deviations that break correlations left in the
  residuals; its per-attribute contributions include cross terms and can
  be negative. The paper's marginal-variance weighting is not offered:
  on standardized data it equals `"identity"`.

- top_k:

  Optional integer. If given, the score is the arithmetic mean of the
  `top_k` largest per-attribute weighted squared residuals within each
  visit, focusing on the most prominent deviations. Only available for
  `weight = "identity"`.

- Sigma:

  Residual covariance matrix used when `weight = "mahalanobis"`;
  estimated from the masked residuals if `NULL`.

- groups:

  Optional attribute of every column. Attributes with several columns
  are nominal attributes with one residual per level; they are scored
  two-sided and contribute half the sum of their squared level residuals
  (half Brier score), also with Mahalanobis weighting. By default every
  column is an attribute.

## Value

An object of class `hsps_visit_deviation_scores`: a list with elements
`score` (numeric vector of visit-level deviation scores), `n_observed`
(number of observed attributes per visit), `residuals` (matrix of
signed, unmasked residuals `obs - pred`), `masked_residuals` (matrix of
direction-masked residuals), `contributions` (matrix of per-attribute
contributions to each score, used for drill-down diagnostics),
`directions` and `weight`.

## Details

Missing observations give missing residuals and contributions. The score
uses the observed attributes and is rescaled to all attributes by
`p / n_observed`; Mahalanobis weighting uses the block of `Sigma` of the
observed attributes, and `top_k` picks among them. Visits without any
observed attribute get a missing score.
