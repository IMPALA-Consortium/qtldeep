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
  transform = NULL,
  residuals = NULL,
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

  In `hsps()`: optional transformations named by attribute, overriding
  the defaults of the data types, see section Attribute settings. In
  `funnel()`: transformation of visit deviation scores before the
  funnel, `"log1p"`, `"log"` or `"none"`; deviation scores are
  right-skewed, and `log1p` tolerates the zero scores of direction
  masks.

- data:

  Data frame of observed values, one row per visit.

- predictions:

  Data frame with the same identifier columns and one column per
  attribute holding predictions on the observation scale, or level
  probabilities for nominal attributes, see section Categorical
  attributes. Rows are matched to `data` by the identifier columns.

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

  Divide the residuals of the scoring methods `"sd"` and `"brier"` by
  the pooled standard deviation of each observed attribute, or of each
  level indicator, so attributes measured in different units are
  comparable.

- types:

  Optional data types named by attribute, e.g.
  `c(alt = "skewed", n_ae = "count")`, see
  [`attribute_settings()`](https://impala-consortium.github.io/qtldeep/reference/attribute_settings.md).

- residuals:

  Optional scoring methods named by attribute, overriding the defaults
  of the data types, see section Attribute settings.

- offsets:

  Optional named offsets of log-transformed attributes for
  `log(x + offset)`; those not named get half their smallest positive
  observed value.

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
`residuals` (one row per visit), the data reference `data_ref`, `counts`
and the scoring settings `method`, the object from `funnel()` or
`quantile_threshold()`; for the latter with `g2` as used. Attribute
scores have one row per level of nominal attributes, identified by
`level`.

`funnel()` and `quantile_threshold()` return the settings as objects of
class `settings_funnel` or `settings_quantile_threshold`, both
inheriting from `settings_scoring`.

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

## Attribute settings

The data type of every attribute follows from its column and `types`; it
sets how observations and predictions are transformed (`transform`) and
how they become a standardized signed residual (`residuals`). Both can
be overridden per attribute; see
[`attribute_settings()`](https://impala-consortium.github.io/qtldeep/reference/attribute_settings.md)
for the types, defaults and choices.

- Skewed attributes are scored on the log scale by default: observations
  and predictions are transformed with `log(x + offset)`, so a residual
  is a log ratio and a doubling counts the same at low and high values.
  `"sqrt"` scores on the square-root scale.

- `residuals = "sd"` divides the difference by the standard deviation of
  the observed values (with `standardize`); `"poisson"` divides it by
  the square root of the predicted count, the default for counts;
  `"deviance"` gives the signed square root of the Poisson deviance.

- Predictions below 0 of attributes that must be non-negative are set to
  0 with a warning; predicted counts below `1e-6` count as `1e-6`.

## Categorical attributes

Factors, logical and character columns are categorical. Ordered factors
are ordinal and scored by rank; predictions are rank scores. Other
categorical attributes with two levels are binary: the observation is 1
for the second level (or `TRUE`) and 0 otherwise, and the prediction is
the probability of the second level. With more levels they are nominal:
`predictions` hold one probability column per level,
`<attribute>_<level>`, summing to 1.

A nominal attribute has one signed residual per level, the indicator of
the observed level minus its predicted probability, so funnels show
which level is over- or under-reported. It contributes half the sum of
its squared level residuals (half Brier score) to the visit deviation
score and counts as one attribute; with two levels this equals the
binary score. Nominal attributes are scored two-sided only.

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
#>    attribute       type transform residuals
#>        cont1 continuous      none        sd
#>        cont2 continuous      none        sd
#>        cont3 continuous      none        sd
#>        cont4 continuous      none        sd
#>       count1 continuous      none        sd
#>         bin1     binary indicator     brier
#>   flagged sites: 1 
#>    lower than expected:
#>    - S001 (score -2.057)
#>   flagged site x attribute combinations: 4 
#>   flagged patients: 2 (2 higher, 0 lower than expected) 
#>   flagged patient x attribute combinations: 13 

# participant means as funnel exposure
scr_patients <- hsps(trial, pred, attrs,
                     method = funnel(exposure = "patients"))

# the paper's empirical quantile scoring
scr_ecdf <- hsps(trial, pred, attrs, method = quantile_threshold(q = 0.9))
scr_ecdf
#> hsps: hierarchical study prediction scores
#>   ecdf (g1: mean, g2: trimmed, alpha: 6.609, q: 0.9)
#>   sites: 10 | patients: 50 | visits: 200 
#>    attribute       type transform residuals
#>        cont1 continuous      none        sd
#>        cont2 continuous      none        sd
#>        cont3 continuous      none        sd
#>        cont4 continuous      none        sd
#>       count1 continuous      none        sd
#>         bin1     binary indicator     brier
#>   flagged sites: 1 of 10 
#>    - S006 (score 7.345)

# cumulative counts scored by Poisson residuals
scr_poisson <- hsps(trial, pred, attrs,
                    types = c(count1 = "cumulative_count"),
                    residuals = c(count1 = "poisson"))
```
