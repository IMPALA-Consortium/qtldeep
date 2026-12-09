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
  offsets = NULL,
  method = c("funnel", "ecdf"),
  ...
)
```

## Arguments

- data:

  Long-format data frame of observed values, one row per visit.

- predictions:

  Data frame with the same identifier columns and one column per
  attribute holding predictions on the observation scale. Rows are
  matched to `data` by the identifier columns.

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
  [`deviation_scores_visit()`](https://impala-consortium.github.io/qtldeep/reference/deviation_scores_visit.md)
  and ADR-0003.

- standardize:

  Divide observations and predictions by the pooled standard deviation
  of each observed attribute so attributes measured in different units
  are comparable.

- types:

  Optional named character vector of data types, `"continuous"` or
  `"skewed"` (positive and skewed, e.g. most laboratory values);
  attributes not named are continuous.

- offsets:

  Optional named offsets of skewed attributes for `log(x + offset)`;
  skewed attributes not named get half their smallest positive observed
  value.

- method:

  Scoring method: `"funnel"` or `"ecdf"`.

- ...:

  Options of the selected method.

  `"funnel"`:

  - `thresholds`: funnel z-score cut-offs, see
    [`flag_z()`](https://impala-consortium.github.io/qtldeep/reference/flag_z.md);
    default `c(-3, -2, 2, 3)`.

  - `exposure`: funnel unit, `"visits"` (default; each visit is a unit)
    or `"patients"` (patient means are the units).

  - `transform`: transformation of visit deviation scores before the
    funnel, `"log1p"` (default), `"log"` or `"none"`. Deviation scores
    are right-skewed; `log1p` tolerates the zero scores of direction
    masks.

  `"ecdf"`:

  - `top_k`: optional mean-of-top-k visit scoring; the visit deviation
    score is the mean of the `top_k` largest attribute contributions, so
    one strongly deviating attribute is not diluted by many others.
    Needs `weight = "identity"`;
    [`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md)
    shares still describe all attributes.

  - `g1`: patient-level aggregation (Equation 4), `"mean"` (default),
    `"median"`, `"sum"` or `"max"`, see
    [`aggregate_patient()`](https://impala-consortium.github.io/qtldeep/reference/aggregate_patient.md).

  - `g2`: site-level aggregation (Equation 5), `"mean"`, `"trimmed"` or
    `"median"`; if `NULL` (default), chosen from site sizes via
    [`recommend_g2()`](https://impala-consortium.github.io/qtldeep/reference/recommend_g2.md).

  - `trim`: trim fraction when `g2 = "trimmed"`; default 0.10.

  - `q`: target upper-tail probability for the threshold; tuned by
    cross-validation when `labels` are supplied and `q = NULL`.

  - `labels`: optional logical/0-1 vector of true site labels, named by
    site; unnamed labels must follow the sorted site identifiers.

  - `metric`: criterion for tuning `q`, `"f1"` (default), `"precision"`
    or `"recall"`.

  - `folds`: cross-validation folds; default 5.

  The threshold `alpha` is in deviation-score units and can be applied
  to new data scored with the same model, see
  [`recalibrate_rolling()`](https://impala-consortium.github.io/qtldeep/reference/recalibrate_rolling.md).

## Value

An `hsps_funnel` or `hsps_ecdf` object.
