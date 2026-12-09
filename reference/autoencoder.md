# Fit an autoencoder to trial data

Fits an LSTM (default) or feed-forward autoencoder that learns normal
trial behaviour from the data, optionally as an ensemble of `n_runs`
fits. The result is a model only:
[`predict()`](https://rdrr.io/r/stats/predict.html) returns the expected
value of every attribute at every visit, on the data scale, and
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
scores observations against these predictions with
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
  model = lstm(),
  n_runs = 1L,
  seed = NULL,
  verbose = TRUE
)

# S3 method for class 'qtldeep_autoencoder'
predict(object, newdata, ...)

# S3 method for class 'qtldeep_autoencoder'
print(x, ...)

feedforward(
  latent_dim = 8L,
  hidden = c(64L, 32L),
  epochs = 50L,
  lr = 0.001,
  dropout = 0.2,
  batch_size = 32L,
  loss = "huber",
  huber_delta = 1,
  device = "cpu"
)

lstm(
  latent_dim = 16L,
  hidden_dim = 32L,
  n_layers = 1L,
  epochs = 50L,
  lr = 0.001,
  dropout = 0.2,
  batch_size = 16L,
  loss = "huber",
  huber_delta = 1,
  reverse = TRUE,
  aux_outcome = NULL,
  aux_weight = 0.5,
  device = "cpu"
)
```

## Arguments

- data:

  Data frame with one row per participant and visit, see section Data.

- site_id, subject_id, visit:

  Names of the identifier columns.

- time:

  Column with the visit date (`Date`) or study day (numeric). Required.

- attributes:

  Character vector of numeric attributes to model; defaults to all
  numeric columns other than the identifiers and `time`.

- types:

  Optional named character vector of data types, `"continuous"` or
  `"skewed"` (positive and skewed, e.g. most laboratory values);
  attributes not named are continuous.

- model:

  Model settings from `lstm()` (default) or `feedforward()`, see section
  Models.

- n_runs:

  Number of fits with different seeds to ensemble;
  [`predict()`](https://rdrr.io/r/stats/predict.html) averages their
  predictions.

- seed:

  Optional random seed; run `r` of an ensemble uses `seed + r - 1`.

- verbose:

  Print training progress.

- object, x:

  A `qtldeep_autoencoder` object from `autoencoder()`.

- newdata:

  Data frame with the identifier, time and attribute columns used in
  `autoencoder()`. With `lstm()`, participants may not have more visits
  than in the training data.

- ...:

  Unused.

- latent_dim:

  Size of the latent code: per participant for `lstm()`, per visit for
  `feedforward()`.

- hidden:

  Widths of the hidden layers of the feed-forward encoder; the decoder
  mirrors them.

- epochs:

  Passes through the training data.

- lr:

  Learning rate of the Adam optimizer.

- dropout:

  Dropout rate.

- batch_size:

  Training batch size: participants for `lstm()`, visits for
  `feedforward()`.

- loss:

  Reconstruction loss, `"huber"` or `"mse"` (squared error) for all
  attributes, or a vector named by attribute overriding the default,
  e.g. `c(alt = "mse")`.

- huber_delta:

  Huber threshold in standard deviations; smaller errors are squared,
  larger ones grow linearly.

- device:

  Torch device, e.g. `"cpu"` or `"cuda"`.

- hidden_dim:

  Width of the LSTM hidden state.

- n_layers:

  Number of stacked LSTM layers.

- reverse:

  Reconstruct each sequence in reverse order.

- aux_outcome:

  Optional numeric outcome per participant, in order of sorted
  participant identifiers, predicted from the latent code by a second
  head.

- aux_weight:

  Weight of the auxiliary loss.

## Value

`autoencoder()` returns an object of class `qtldeep_autoencoder` with
the fitted `models` of all runs, `model_type`, `n_runs`, the data
preparation (`prep`), `attributes`, the identifier columns (`keys`), the
`time` column and a reference to the training data (`data_ref`, see
[hsps_dataref](https://impala-consortium.github.io/qtldeep/reference/hsps_dataref.md)).

[`predict()`](https://rdrr.io/r/stats/predict.html) returns a data frame
with the identifier and time columns and one prediction column per
attribute, ordered by participant and time, with predictions also where
values are missing.

`lstm()` and `feedforward()` return the settings as objects of class
`qtldeep_lstm` or `qtldeep_feedforward`.

## Data

`data` has one row per participant and visit that took place and one
column per attribute:

- `time` holds the visit date or study day. Visits are ordered by it;
  the visit identifier does not have to encode order, and skipped,
  delayed or unscheduled visits keep their spacing.

- Attributes are numeric and as collected. Declare positive, skewed
  attributes such as most laboratory values in `types`; they are
  modelled and scored on the log scale. Event counts are given as
  cumulative counts per participant.

- Missing values are allowed and left missing; every visit needs at
  least one observed attribute.

The data preparation is learned from `data` and reused unchanged for new
data: skewed attributes are transformed with `log(x + offset)`, all
attributes are standardized, and missing values are filled with the
training mean. The models also receive which values were observed and
the days since the first and the previous visit, and learn only from
observed values.

## Models

`lstm()` and `feedforward()` hold the model and training settings passed
as `model`:

- `lstm()` (default) reads each participant's visits in time order and
  compresses them into one latent code per participant; the decoder
  reconstructs every visit from it.

- `feedforward()` learns each visit on its own, with the days since the
  participant's first visit as time input.

Both are trained with the Huber loss by default.

## See also

[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
to score a fitted model,
[`hsps()`](https://impala-consortium.github.io/qtldeep/reference/hsps.md)
to score predictions of any model,
[`simulate_trial()`](https://impala-consortium.github.io/qtldeep/reference/simulate_trial.md)
for example data and
[`vignette("funnel-scoring")`](https://impala-consortium.github.io/qtldeep/articles/funnel-scoring.md)
for a worked example.

## Examples

``` r
if (requireNamespace("torch", quietly = TRUE) &&
    torch::torch_is_installed()) {
  sim <- simulate_trial(n_sites = 6, subjects_per_site = 5, n_visits = 4,
                        seed = 1)
  trial <- sim$data

  # LSTM autoencoder; few epochs keep the example fast
  m <- autoencoder(trial, time = "day",
                   attributes = sim$attributes$name,
                   model = lstm(epochs = 5), seed = 1, verbose = FALSE)
  m

  # expected values on the data scale
  head(predict(m, trial))

  # score the training data
  scr <- score(m)
  scr

  # squared error for the count attribute, Huber for the others
  m_mse <- autoencoder(trial, time = "day",
                       attributes = sim$attributes$name,
                       model = lstm(epochs = 5, loss = c(count1 = "mse")),
                       seed = 1, verbose = FALSE)
  m_mse
}
#> qtldeep autoencoder
#>   model: lstm | runs: 1 
#>   attributes: cont1, cont2, cont3, cont4, count1, bin1 
#>   losses: huber (delta 1) for cont1, cont2, cont3, cont4, bin1; mse for count1 
#>   data: Reference to `trial` (120 rows, 10 columns)
```
