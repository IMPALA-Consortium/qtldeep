# Fit an autoencoder to long-format trial data

Prepares per-subject sequences, normalizes the attributes and fits a
feed-forward or LSTM autoencoder, optionally as an ensemble of `n_runs`
fits. The result is a model only:
[`predict()`](https://rdrr.io/r/stats/predict.html) returns
reconstructions on the data scale and
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
scores them with
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md).

## Usage

``` r
autoencoder(
  data,
  site_id = "site_id",
  subject_id = "subject_id",
  visit = "visit",
  attributes = NULL,
  model = c("lstm_ae", "ae"),
  model_args = list(),
  n_runs = 1L,
  seed = NULL,
  normalize = TRUE,
  verbose = TRUE
)
```

## Arguments

- data:

  Long-format data frame with one row per visit.

- site_id, subject_id, visit:

  Names of the identifier columns.

- attributes:

  Character vector of numeric attributes to model; defaults to all
  numeric columns other than the identifiers.

- model:

  `"lstm_ae"` (default, captures within-subject temporal dependencies)
  or `"ae"` (feed-forward, visits independent).

- model_args:

  Named list of extra arguments passed to
  [`ae_fit()`](https://impala-consortium.github.io/qtldeep/reference/ae_fit.md)
  or
  [`lstm_ae_fit()`](https://impala-consortium.github.io/qtldeep/reference/lstm_ae_fit.md).

- n_runs:

  Number of model fits (with different seeds) to ensemble;
  [`predict()`](https://rdrr.io/r/stats/predict.html) averages their
  reconstructions.

- seed:

  Optional base random seed; run `r` uses `seed + r - 1`.

- normalize:

  Z-score normalize attributes before modeling.

- verbose:

  Print progress.

## Value

An object of class `qtldeep_autoencoder` with the fitted `models` of all
runs, `model_type`, `n_runs`, the normalization parameters (`prep`),
`attributes`, the identifier columns (`keys`) and a reference to the
training data (`data_ref`, see
[hsps_dataref](https://impala-consortium.github.io/qtldeep/reference/hsps_dataref.md)).
