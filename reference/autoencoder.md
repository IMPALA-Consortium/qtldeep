# Fit an autoencoder to trial data

Prepares the data (see below), builds per-participant sequences and fits
a feed-forward or LSTM autoencoder, optionally as an ensemble of
`n_runs` fits. The result is a model only:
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
  time,
  attributes = NULL,
  types = NULL,
  model = c("lstm_ae", "ae"),
  model_args = list(),
  n_runs = 1L,
  seed = NULL,
  verbose = TRUE
)
```

## Arguments

- data:

  Data frame with one row per participant and visit.

- site_id, subject_id, visit:

  Names of the identifier columns.

- time:

  Column with the visit date (`Date`) or study day (numeric).

- attributes:

  Character vector of numeric attributes to model; defaults to all
  numeric columns other than the identifiers and `time`.

- types:

  Named character vector of data types, `"continuous"` or `"skewed"`
  (positive and skewed, e.g. most laboratory values); attributes not
  named are continuous.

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

- verbose:

  Print progress.

## Value

An object of class `qtldeep_autoencoder` with the fitted `models` of all
runs, `model_type`, `n_runs`, the data preparation (`prep`),
`attributes`, the identifier columns (`keys`), the `time` column and a
reference to the training data (`data_ref`, see
[hsps_dataref](https://impala-consortium.github.io/qtldeep/reference/hsps_dataref.md)).

## Details

The data needs one row per participant and visit that took place, with
the visit date or study day in `time` (see ADR-0009). Visits are ordered
by `time`; the visit identifier does not have to encode order.
Attributes of type `"skewed"` are log-transformed, and all attributes
are standardized with parameters learned from `data` and reused for new
data (see ADR-0011). Missing values are filled with the training mean;
the models also receive which values were observed and the time since
the first and the previous visit, and learn only from observed values
(see ADR-0012).
