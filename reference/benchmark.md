# Benchmark anomaly-detection methods on a simulated trial

Fits each requested method to the simulated data, computes site-level
deviation scores, and evaluates discrimination against the true site
labels (AUC) plus precision, recall and F1 at the empirical `q`-quantile
threshold.

## Usage

``` r
benchmark(
  sim,
  methods = c("lstm_ae", "ae", "zscore"),
  q = 0.9,
  directions = "two-sided",
  model_args = list(),
  verbose = TRUE
)
```

## Arguments

- sim:

  A `qtldeep_sim` object from
  [`simulate_trial()`](https://impala-consortium.github.io/qtldeep/reference/simulate_trial.md).

- methods:

  Character vector: `"lstm_ae"`, `"ae"` and/or `"zscore"` (a
  parametric-style baseline using global z-scores).

- q:

  Upper-tail probability used for flagging.

- directions:

  Per-attribute risk directions passed to
  [`deviation_scores_visit()`](https://impala-consortium.github.io/qtldeep/reference/deviation_scores_visit.md);
  use `"under"`/`"over"` for attributes with a one-sided reporting risk
  (recycled).

- model_args:

  Named list of extra arguments passed to
  [`ae_fit()`](https://impala-consortium.github.io/qtldeep/reference/ae_fit.md)
  and
  [`lstm_ae_fit()`](https://impala-consortium.github.io/qtldeep/reference/lstm_ae_fit.md)
  (elements `ae` and `lstm_ae`).

- verbose:

  Print progress.

## Value

A data frame with one row per method and columns `auc`, `precision`,
`recall`, `f1`.
