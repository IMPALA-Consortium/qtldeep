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
funnel(
  thresholds = c(-3, -2, 2, 3),
  exposure = c("visits", "patients"),
  transform = c("log1p", "log", "none")
)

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
  method = funnel()
)

quantile_threshold(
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

- thresholds:

  Funnel z-score cut-offs: lower red, lower amber, upper amber and upper
  red, see
  [`flag_z()`](https://impala-consortium.github.io/qtldeep/reference/flag_z.md).

- exposure:

  Funnel unit: `"visits"` (each visit is a unit) or `"patients"`
  (participant means are the units).

- transform:

  Transformation of visit deviation scores before the funnel: `"log1p"`,
  `"log"` or `"none"`. Deviation scores are right-skewed; `log1p`
  tolerates the zero scores of direction masks.

- data:

  Data frame of observed values, one row per visit.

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
  [`deviation_scores_visit()`](https://impala-consortium.github.io/qtldeep/reference/deviation_scores_visit.md).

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

  Scoring method settings from `funnel()` (default) or
  `quantile_threshold()`, see section Scoring methods.

- top_k:

  Optional mean-of-top-k visit scoring; the visit deviation score is the
  mean of the `top_k` largest attribute contributions, so one strongly
  deviating attribute is not diluted by many others. Needs
  `weight = "identity"`.

- g1:

  Participant-level aggregation (Equation 4): `"mean"`, `"median"`,
  `"sum"` or `"max"`.

- g2:

  Site-level aggregation (Equation 5): `"mean"`, `"trimmed"` or
  `"median"`; if `NULL`, chosen from site sizes via
  [`recommend_g2()`](https://impala-consortium.github.io/qtldeep/reference/recommend_g2.md).

- trim:

  Trim fraction when `g2 = "trimmed"`.

- q:

  Target upper-tail probability for the threshold; tuned by
  cross-validation when `labels` are supplied and `q = NULL`.

- labels:

  Optional logical or 0/1 vector of true site labels, named by site;
  unnamed labels must follow the sorted site identifiers.

- metric:

  Criterion for tuning `q`: `"f1"`, `"precision"` or `"recall"`.

- folds:

  Cross-validation folds.

## Value

An object of class `c("hsps_funnel", "hsps")` with `site_funnel`,
`patient_funnel`, `attribute_scores`, `patient_attribute_scores` and
`flags`, or `c("hsps_ecdf", "hsps")` with `patient_scores`,
`site_scores`, `threshold` and `flags`; both with the learned `params`,
`residuals` (one row per visit), the data reference `data_ref`,
`counts`, `method` and the scoring settings.

`funnel()` and `quantile_threshold()` return the settings as objects of
class `qtldeep_funnel` or `qtldeep_quantile_threshold`.

## Details

Both result classes inherit from `hsps` and keep summaries, the
parameters learned while scoring (attribute standard deviations,
residual covariance for Mahalanobis weighting) and the signed
standardized residuals per visit, so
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
exposure counts observed values only.

Attributes declared `"skewed"` in `types` are scored on the log scale:
observations and predictions are transformed with `log(x + offset)`, so
a residual is a log ratio and a doubling counts the same at low and high
values. Predictions below 0 are set to 0 with a warning.

## Scoring methods

`funnel()` and `quantile_threshold()` hold the settings passed as
`method`:

- `funnel()` (default; class `hsps_funnel`): visit deviation scores are
  transformed and averaged per site; the site mean is standardized
  against its exposure with a funnel z-score, so small sites are not
  over-flagged. Both sides are flagged: high means the model fits the
  site worse than expected, low means unusually well, e.g. too little
  variability, copied or imputed values. Signed residuals give z-scores
  per site or participant and attribute, flagged on the side(s) given by
  `directions`.

- `quantile_threshold()` (class `hsps_ecdf`): the paper's empirical
  quantile scoring. Visit deviation scores are aggregated to
  participants with `g1` and to sites with `g2`, and sites above the
  empirical quantile threshold are flagged. The threshold `alpha` is in
  deviation-score units and can be applied to new data scored with the
  same model, see
  [`recalibrate_rolling()`](https://impala-consortium.github.io/qtldeep/reference/recalibrate_rolling.md).

## See also

[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
to score a fitted
[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md),
[`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md)
and
[`plot.hsps_funnel()`](https://impala-consortium.github.io/qtldeep/reference/plot.hsps_funnel.md)
to explore the scores.

## Examples

``` r
sim <- simulate_trial(n_sites = 10, subjects_per_site = 5, n_visits = 4,
                      seed = 1)
trial <- sim$data
attrs <- sim$attributes$name

# a naive model: every value is predicted by the study mean
pred <- trial
pred[attrs] <- lapply(trial[attrs], function(x) rep(mean(x), length(x)))

# funnel scoring (default)
scr <- hsps(trial, pred, attrs)
scr
#> hsps: hierarchical study prediction scores
#>   funnel (exposure: visits, transform: log1p, thresholds: -3/-2/2/3)
#>   sites: 10 | patients: 50 | visits: 200 
#>   flagged sites: 1 
#>    lower than expected:
#>    - S001 (score -2.111)
#>   flagged site x attribute combinations: 3 
#>   flagged patients: 1 (1 higher, 0 lower than expected) 
#>   flagged patient x attribute combinations: 13 

# participant means as funnel exposure
scr_patients <- hsps(trial, pred, attrs,
                     method = funnel(exposure = "patients"))

# the paper's empirical quantile scoring
scr_ecdf <- hsps(trial, pred, attrs, method = quantile_threshold(q = 0.9))
scr_ecdf
#> hsps: hierarchical study prediction scores
#>   ecdf (g1: mean, g2: trimmed, alpha: 6.554, q: 0.9)
#>   sites: 10 | patients: 50 | visits: 200 
#>   flagged sites: 1 of 10 
#>    - S006 (score 7.467)
```
