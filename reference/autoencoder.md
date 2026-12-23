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
  covariates = NULL,
  types = NULL,
  transform = NULL,
  residuals = NULL,
  max_levels = 7L,
  model = lstm(),
  cross_fit = FALSE,
  site_folds = NULL,
  n_runs = 1L,
  seed = NULL,
  verbose = TRUE
)

# S3 method for class 'qtldeep_autoencoder'
predict(object, newdata, ...)

# S3 method for class 'qtldeep_autoencoder'
print(x, ...)

# S3 method for class 'qtldeep_autoencoder'
plot(x, ...)

feedforward(
  latent_dim = 8L,
  hidden = c(64L, 32L),
  epochs = NULL,
  lr = 0.001,
  dropout = 0.2,
  batch_size = NULL,
  weight_decay = 1e-04,
  validation = NULL,
  patience = 10L,
  tolerance = 0.03,
  refit = TRUE,
  loss = NULL,
  huber_delta = 1,
  device = "cpu",
  masking = "none",
  mask_rate = 0.2
)

lstm(
  latent_dim = 16L,
  hidden_dim = 32L,
  n_layers = 1L,
  epochs = NULL,
  lr = 0.001,
  dropout = 0.2,
  batch_size = NULL,
  weight_decay = 1e-04,
  validation = NULL,
  patience = 10L,
  tolerance = 0.03,
  refit = TRUE,
  loss = NULL,
  huber_delta = 1,
  reverse = TRUE,
  aux_outcome = NULL,
  aux_weight = 0.5,
  device = "cpu",
  bidirectional = FALSE,
  masking = "none",
  mask_rate = 0.2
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

  Character vector of attributes to model; defaults to all numeric,
  logical and factor columns other than the identifiers, `time` and
  `covariates`.

- covariates:

  Optional character vector of covariate columns, see section
  Covariates.

- types:

  Optional data types named by attribute, e.g.
  `c(alt = "skewed", n_ae = "count")`, see
  [`attribute_settings()`](https://impala-consortium.github.io/qtldeep/reference/attribute_settings.md).

- transform, residuals:

  Optional transformations and scoring methods named by attribute,
  overriding the defaults of the data types, see
  [`attribute_settings()`](https://impala-consortium.github.io/qtldeep/reference/attribute_settings.md).
  `residuals` is used by
  [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md).

- max_levels:

  Largest number of levels of a nominal attribute.

- model:

  Model settings from `lstm()` (default) or `feedforward()`, see section
  Models.

- cross_fit:

  Fit one model per fold of sites and score every site with the model
  that did not see it, see section Cross-fitting.

- site_folds:

  Number of folds of sites; `NULL` derives it from the number of sites,
  see section Cross-fitting.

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

  Data frame with the identifier, time, attribute and covariate columns
  used in `autoencoder()`. With `lstm()`, participants may not have more
  visits than in the training data.

- ...:

  Unused.

- latent_dim:

  Size of the latent code: per participant for `lstm()`, per visit for
  `feedforward()`.

- hidden:

  Widths of the hidden layers of the feed-forward encoder; the decoder
  mirrors them.

- epochs:

  Passes through the training data; with early stopping the upper limit.
  `NULL` derives it from the data, see section Models.

- lr:

  Learning rate of the AdamW optimizer.

- dropout:

  Dropout rate.

- batch_size:

  Training batch size: participants for `lstm()`, visits for
  `feedforward()`; `NULL` derives it from the data, see section Models.

- weight_decay:

  Strength of the decoupled weight decay; `0` turns it off. See section
  Regularization.

- validation:

  Share of participants held out for early stopping; `NULL` derives it
  from the data, `0` turns early stopping off. See section
  Regularization.

- patience:

  Epochs without improvement on the held-out participants before
  training stops.

- tolerance:

  Relative improvement of the loss on the held-out participants that
  counts; the best epoch is the earliest within it of the lowest loss.
  See section Regularization.

- refit:

  Train again on all participants for the best number of epochs after
  early stopping.

- loss:

  Optional training loss overrides: one loss for all numeric and ordinal
  attributes, or a vector named by attribute, e.g.
  `c(alt = "mse", n_ae = "poisson")`. `NULL` uses the defaults of the
  data types, see section Attribute settings.

- huber_delta:

  Huber threshold in standard deviations; smaller errors are squared,
  larger ones grow linearly.

- device:

  Torch device, e.g. `"cpu"` or `"cuda"`.

- masking:

  Mask values in the input so they are predicted from the rest:
  `"none"`, `"attribute"` (an attribute at all visits of a participant)
  or `"value"` (single values; `lstm()` only). See section Masking.

- mask_rate:

  Share of attributes or values masked in each training batch; with
  `"value"` also sets the number of prediction passes.

- hidden_dim:

  Width of the LSTM hidden state.

- n_layers:

  Number of stacked LSTM layers.

- reverse:

  Order in which the decoder reconstructs the visits: `TRUE` from last
  to first. Independent of `bidirectional`, which sets how the encoder
  reads them.

- aux_outcome:

  Optional numeric outcome per participant, in order of sorted
  participant identifiers, predicted from the latent code by a second
  head.

- aux_weight:

  Weight of the auxiliary loss.

- bidirectional:

  How the encoder reads the visits: `TRUE` reads each participant's
  visits forwards and backwards and builds the latent code from the
  final states of both directions. Independent of `reverse`, which sets
  the order in which the decoder reconstructs the visits; the decoder
  always runs in one direction.

## Value

`autoencoder()` returns an object of class `qtldeep_autoencoder` with
the fitted `models` of all runs, the model settings `model` (the object
from `lstm()` or `feedforward()`), `n_runs`, the data preparation
(`prep`), `attributes`, `covariates`, the identifier columns (`keys`),
the `time` column and a reference to the training data (`data_ref`, see
[hsps_dataref](https://impala-consortium.github.io/qtldeep/reference/hsps_dataref.md)).

[`predict()`](https://rdrr.io/r/stats/predict.html) returns a data frame
with the identifier and time columns and one prediction column per
attribute, ordered by participant and time, with predictions also where
values are missing. Predictions are on the data scale; counts trained
with the Poisson loss get expected counts, ordinal attributes rank
scores, binary attributes the probability of their second level, and
nominal attributes the most likely level followed by one probability
column per level, `<attribute>_<level>`.

`lstm()` and `feedforward()` return the settings as objects of class
`settings_lstm` or `settings_feedforward`, both inheriting from
`settings_model`.

## Data

`data` has one row per participant and visit that took place and one
column per attribute:

- `time` holds the visit date or study day. Visits are ordered by it;
  the visit identifier does not have to encode order, and skipped,
  delayed or unscheduled visits keep their spacing.

- Numeric attributes are given as collected. State their data type in
  `types`: `"skewed"` for positive, skewed values such as most
  laboratory values, `"count"` for events per visit and
  `"cumulative_count"` for events up to each visit; other numeric
  attributes are continuous.

- Categorical attributes are factors, logical or character columns. With
  two levels they are binary, with more levels nominal; ordered factors
  are ordinal. Convert numeric codes of categories to factors.

- Missing values are allowed and left missing; every visit needs at
  least one observed attribute.

The data type sets how an attribute is transformed, trained and scored;
`transform`, `residuals` and the `loss` of `lstm()` or `feedforward()`
override this per attribute, see
[`attribute_settings()`](https://impala-consortium.github.io/qtldeep/reference/attribute_settings.md).
The settings are stored with the model, and
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
reuses them.

The data preparation is learned from `data` and reused unchanged for new
data: numeric attributes are transformed (e.g. `log(x + offset)` for
skewed attributes), ordinal attributes are coded by rank, and both are
standardized and their missing values filled with the training mean.
Attributes trained with the Poisson loss keep their counts. Binary
attributes are coded 0 and 1 and nominal attributes as one indicator per
level; missing values of these are filled with the training share. The
models also receive which values were observed and the days since the
first and the previous visit, and learn only from observed values.

## Covariates

`covariates` are characteristics of a participant, such as country or
age group, that condition the expected values. They are never predicted,
never part of the loss and never scored. Only the decoder receives them,
next to the latent code, so the expected values can differ between
groups of participants.

- A covariate is constant within each participant and has no missing
  values.

- Categorical covariates are encoded like categorical attributes, with
  no limit on the number of levels; numeric and ordinal covariates are
  standardized.

- A level of a categorical covariate found at a single site stops the
  fit: the covariate would identify that site, and the model would learn
  the site's anomaly as expected. Merge rare levels or use a coarser
  grouping, such as region instead of country. Levels at fewer than 3
  sites or with fewer than 10 participants give a warning. Numeric
  covariates that are constant per site can identify a site as well;
  they are not checked.

- [`predict()`](https://rdrr.io/r/stats/predict.html) and
  [`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
  need the covariates in `newdata`. Levels not seen in training give a
  warning; these participants get no effect of the covariate.

Levels of binary and nominal attributes with fewer than 10 participants
give a warning as well.

## Models

`lstm()` and `feedforward()` hold the model and training settings passed
as `model`:

- `lstm()` (default) reads each participant's visits in time order and
  compresses them into one latent code per participant; the decoder
  reconstructs every visit from it. With `bidirectional = TRUE` the
  encoder reads the visits in both directions; `reverse` independently
  sets the order in which the decoder reconstructs them.

- `feedforward()` learns each visit on its own, with the days since the
  participant's first visit as time input.

By default, both are trained with the Huber loss for continuous, skewed,
cumulative count and ordinal attributes, the Poisson loss for counts,
the binary cross-entropy for binary and the cross-entropy over the
levels for nominal attributes.

`epochs` and `batch_size` left `NULL` are derived from the number of
training units `n`, participants for `lstm()` and visits for
`feedforward()`: the batch size is `n / 30` rounded, within 8 to 128
(`lstm()`) or 32 to 512 (`feedforward()`), and the number of epochs
gives about 3,000 updates, within 20 to 300. The fitted model keeps the
values used in `model`; [`print()`](https://rdrr.io/r/base/print.html)
marks them as derived.

## Regularization

Training is regularized by default:

- Decoupled weight decay (AdamW) with strength `weight_decay`.

- Early stopping: a share `validation` of the participants is held out,
  drawn within sites and never split; sites with one participant stay in
  training. Left `NULL`, the share holds out 10% of the participants, at
  least 20 and at most 200, and none below 40 participants. Training
  stops after `patience` epochs in which the loss on the held-out
  participants did not fall by more than `tolerance` (relative), and
  keeps the weights of the earliest epoch within `tolerance` of the
  lowest loss, close to the elbow of the loss curve; `epochs` is an
  upper limit. With `refit = TRUE`, the model is then trained again on
  all participants for the best number of epochs; otherwise held-out
  participants are scored by a model that has not seen them.

Each run keeps its losses per epoch, its best epoch and its held-out
participants in `training`.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws the loss
per epoch of each run on the training participants and, with early
stopping, on the held-out participants, with the best epoch marked; the
training loss is averaged over the batches of an epoch, with dropout.

## Cross-fitting

With `cross_fit = TRUE`, sites are split into `site_folds` folds of
similar numbers of participants and one model per fold is trained on the
other folds; every site is predicted and scored by the model that did
not see it, new sites by the average of all fold models. Left `NULL`,
`site_folds` is 5, one site per fold below 10 sites, and below 4 sites
the model is fitted without cross-fitting.

The fold models are trained together. After every epoch, each
participant's loss under the model of its own fold is computed; training
stops after `patience` epochs in which their mean did not fall by more
than one standard error, and all fold models keep the weights of the
earliest epoch within one standard error of the lowest mean (the
one-standard-error rule). `validation`, `tolerance` and `refit` are not
used. [`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws the
mean out-of-fold loss with a band of one standard error.

## Masking

Without masking, a model predicts each value from inputs that include
that same value, so a wrong but plausible value is copied and leaves no
residual. `masking` in `lstm()` or `feedforward()` masks values in the
input, like missing values, and trains the model to predict them from
the rest:

- `"attribute"` masks an attribute at all visits of a participant; it is
  predicted from the other attributes, the covariates and time. This
  reveals values that contradict the other attributes, such as values
  swapped between participants. Needs at least two attributes.

- `"value"` (`lstm()` only) masks single values; the participant's other
  visits and the other attributes at the same visit stay unmasked. This
  also reveals values that contradict the participant's history, such as
  permuted or repeated visits.

In training, a share `mask_rate` of the attributes or values is masked
at random in every batch, and the loss covers the masked values only.
[`predict()`](https://rdrr.io/r/stats/predict.html),
[`score()`](https://impala-consortium.github.io/qtldeep/reference/score.md)
and early stopping apply the model's masking automatically: every value
is predicted once while masked, in one pass per attribute for
`"attribute"` or in `ceiling(1 / mask_rate)` passes for `"value"`.
Prediction therefore takes as many times longer as there are passes;
with `"attribute"`, runtime grows with the number of attributes.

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

  # Poisson loss for the count attribute, Huber for the others
  m_poisson <- autoencoder(trial, time = "day",
                           attributes = sim$attributes$name,
                           model = lstm(epochs = 5,
                                        loss = c(count1 = "poisson")),
                           seed = 1, verbose = FALSE)
  m_poisson

  # Country as covariate: sites S001 to S003 report three more events
  trial_country <- trial
  trial_country$country <- ifelse(
    trial_country$site_id %in% c("S001", "S002", "S003"), "high", "low"
  )
  trial_country$count1 <- trial_country$count1 +
    3L * (trial_country$country == "high")
  m_country <- autoencoder(trial_country, time = "day",
                           attributes = c("cont1", "count1"),
                           covariates = "country",
                           model = lstm(epochs = 5), seed = 1,
                           verbose = FALSE)
  m_country

  # predictions and scores cover the attributes only
  head(predict(m_country, trial_country))
}
#>   site_id subject_id visit day       cont1   count1
#> 1    S001   S001-001     1   0 -0.04498200 3.873482
#> 2    S001   S001-001     2  14 -0.03299125 3.960377
#> 3    S001   S001-001     3  28 -0.01316718 4.090614
#> 4    S001   S001-001     4  42  0.01999817 4.290325
#> 5    S001   S001-002     1   0 -0.01915771 3.919732
#> 6    S001   S001-002     2  14 -0.00905380 4.003126
```
