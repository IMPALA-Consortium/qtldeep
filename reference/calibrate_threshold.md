# Threshold calibration and flagging (Equations 6-7)

Calibrates the site-level alert threshold from validation site scores
using the empirical cumulative distribution function (ECDF). When `q` is
`NULL` and true site labels are available, the upper-tail probability
`q*` is tuned by k-fold cross-validation to optimize the chosen
performance criterion; otherwise `q` defaults to 0.95.

## Usage

``` r
calibrate_threshold(
  site_scores,
  q = NULL,
  labels = NULL,
  metric = c("f1", "precision", "recall"),
  folds = 5L,
  q_grid = seq(0.5, 0.995, by = 0.005)
)
```

## Arguments

- site_scores:

  Numeric vector of site-level deviation scores, named by site
  identifier where possible.

- q:

  Target upper-tail probability in (0, 1). If `NULL`, tuned by
  cross-validation when `labels` are supplied, else set to 0.95.

- labels:

  Optional logical or 0/1 vector of true site anomaly labels, used to
  tune `q*`. Named labels are matched to the names of `site_scores`;
  unnamed labels must be in the order of `site_scores`.

- metric:

  Performance criterion for tuning: `"f1"`, `"precision"` or `"recall"`.

- folds:

  Number of cross-validation folds (default 5).

- q_grid:

  Candidate values of `q` searched during tuning.

## Value

An object of class `hsps_threshold`: a list with `alpha` (the empirical
quantile threshold), `q`, and (when tuned) the cross-validation curve
`cv`.
