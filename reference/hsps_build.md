# Score data and predictions with a given data reference

Shared by
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
and
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md),
which record the data reference differently.

## Usage

``` r
hsps_build(
  data,
  predictions,
  attributes,
  keys,
  ref,
  directions = "two-sided",
  weight = c("identity", "mahalanobis"),
  standardize = TRUE,
  types = NULL,
  transform = NULL,
  residuals = NULL,
  offsets = NULL,
  method = funnel()
)
```

## Arguments

- data:

  Data frame of observed values, one row per visit.

- predictions:

  Data frame with the same identifier columns and one column per
  attribute holding predictions on the observation scale, or level
  probabilities for nominal attributes, see section Categorical
  attributes. Rows are matched to `data` by the identifier columns.

- attributes:

  Character vector of attribute columns to score.

- keys:

  Named identifier columns: `site_id`, `subject_id`, `visit`.

- ref:

  An `hsps_dataref` for `data`.

- directions:

  Per-attribute risk directions (`"two-sided"`, `"under"` or `"over"`);
  recycled.

- weight:

  Deviation-score weighting: `"identity"` (default) sums the squared
  standardized residuals; `"mahalanobis"` weights them by the inverse
  residual covariance, so deviations that break correlations left in the
  residuals count more. Mahalanobis helps most for per-attribute models
  such as regressions; reconstruction models leave residuals nearly
  uncorrelated. Its per-attribute contributions include cross terms and
  can be negative, so
  [`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md)
  ratios and shares are approximate. See
  [`deviation_scores_visit()`](https://impala-consortium.github.io/qtldeep/reference/deviation_scores_visit.md).

- standardize:

  Divide the residuals of the scoring methods `"sd"` and `"brier"` by
  the pooled standard deviation of each observed attribute, or of each
  level indicator, so attributes measured in different units are
  comparable.

- types:

  Optional data types named by attribute, e.g.
  `c(alt = "skewed", n_ae = "count")`, see
  [`attribute_settings()`](https://impala-consortium.github.io/qtldeep/reference/attribute_settings.md).

- transform:

  In
  [`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md):
  optional transformations named by attribute, overriding the defaults
  of the data types, see section Attribute settings. In
  [`funnel()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md):
  transformation of visit deviation scores before the funnel, `"log1p"`,
  `"log"` or `"none"`; deviation scores are right-skewed, and `log1p`
  tolerates the zero scores of direction masks.

- residuals:

  Optional scoring methods named by attribute, overriding the defaults
  of the data types, see section Attribute settings.

- offsets:

  Optional named offsets of log-transformed attributes for
  `log(x + offset)`; those not named get half their smallest positive
  observed value.

- method:

  Scoring method settings from
  [`funnel()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
  (default) or
  [`quantile_threshold()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md),
  see section Scoring methods.

## Value

An `hsps_funnel` or `hsps_ecdf` object.
