# Hierarchical study prediction scores (hsps)

Model-agnostic scoring layer: takes observed values and predictions from
any model (LSTM autoencoder, GLM, PCA reconstruction, ...), computes
standardized signed residuals and visit-level deviation scores, and
scores sites and patients with the selected `method`.
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
does the same for a fitted
[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md).

## Usage

``` r
hsps(
  data,
  predictions,
  attributes,
  site_id = "site_id",
  subject_id = "subject_id",
  visit = "visit",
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

- site_id, subject_id, visit:

  Names of the identifier columns.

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

An object of class `c("hsps_funnel", "hsps")` with `site_funnel`,
`patient_funnel`, `attribute_scores`, `patient_attribute_scores` and
`flags`, or `c("hsps_ecdf", "hsps")` with `patient_scores`,
`site_scores`, `threshold` and `flags`; both with the learned `params`,
`residuals` (one row per visit), the data reference `data_ref`,
`counts`, `method` and the scoring settings.

## Details

- `"funnel"` (class `hsps_funnel`): visit deviation scores are
  transformed (default `log1p`) and averaged per site; the site mean is
  standardized against its exposure with
  [`funnel_score()`](https://impala-consortium.github.io/qtldeep/reference/funnel_score.md),
  so small sites are not over-flagged. Both sides are flagged: high
  means the model fits the site worse than expected, low means unusually
  well, e.g. too little variability, copied or imputed values.
  `attribute_scores` and `patient_attribute_scores` hold signed funnel
  z-scores per site or patient and attribute, flagged on the side(s)
  given by `directions`. See ADR-0003.

- `"ecdf"` (class `hsps_ecdf`): the paper's empirical quantile scoring.
  Visit deviation scores are aggregated to patients with `g1` and to
  sites with `g2`, and sites above the empirical quantile threshold from
  [`calibrate_threshold()`](https://impala-consortium.github.io/qtldeep/reference/calibrate_threshold.md)
  are flagged. See ADR-0007.

Both classes inherit from `hsps` and keep summaries, the parameters
learned while scoring (attribute standard deviations, residual
covariance for Mahalanobis weighting) and the signed standardized
residuals per visit, so
[`as.data.frame.hsps()`](https://impala-consortium.github.io/qtldeep/reference/as.data.frame.hsps.md)
and
[`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md)
need neither data nor predictions. The observed data is referenced by
name, see
[hsps_dataref](https://impala-consortium.github.io/qtldeep/reference/hsps_dataref.md);
pass predictions to
[`plot.hsps_funnel()`](https://impala-consortium.github.io/qtldeep/reference/plot.hsps_funnel.md)
where a plot shows them.

Flags are per site and per attribute without multiplicity adjustment.

Observations may be missing; predictions may not be missing where a
value is observed. A missing observation gives a missing residual. Visit
deviation scores use the observed attributes, rescaled to all
attributes; visits without any observed attribute are not scored. Funnel
exposure counts observed values only. See ADR-0010.

Attributes declared `"skewed"` in `types` are scored on the log scale:
observations and predictions are transformed with `log(x + offset)`, so
a residual is a log ratio and a doubling counts the same at low and high
values. Predictions below 0 are set to 0 with a warning. See ADR-0013.
