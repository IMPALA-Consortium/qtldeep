# Fit an LSTM autoencoder for sequential visit data (Section 2.2.2)

Trains a sequence-to-sequence LSTM autoencoder on per-participant visit
sequences. The input of a visit is its values, which of them were
observed and its two time inputs; the encoder compresses a participant's
visits into a latent vector (the transformed final hidden state), and
the decoder unrolls from this code to reconstruct the values, optionally
in reverse order. The loss is computed on observed values only, see
[`masked_loss()`](https://impala-consortium.github.io/qtldeep/reference/masked_loss.md).
An optional auxiliary head can simultaneously predict an outcome (e.g. a
QTL metric) from the latent code.

## Usage

``` r
lstm_ae_fit(
  prepared,
  attributes = NULL,
  latent_dim = 16L,
  hidden_dim = 32L,
  n_layers = 1L,
  epochs = 50L,
  lr = 0.001,
  dropout = 0.2,
  batch_size = 16L,
  weight_decay = 0,
  holdout = NULL,
  patience = 10L,
  tolerance = 0,
  loss = NULL,
  huber_delta = 1,
  reverse = TRUE,
  aux_outcome = NULL,
  aux_weight = 0.5,
  device = "cpu",
  bidirectional = FALSE,
  masking = "none",
  mask_rate = 0.2,
  seed = NULL,
  verbose = TRUE
)
```

## Arguments

- prepared:

  Prepared data from
  [`prep_apply()`](https://impala-consortium.github.io/qtldeep/reference/prep_apply.md);
  uses `x`, `mask`, `time`, `types` and `columns`.

- attributes:

  Attribute names; those of `prepared` if `NULL`.

- latent_dim:

  Size of the latent code `z`.

- hidden_dim:

  Width of the LSTM hidden state.

- n_layers:

  Number of stacked LSTM layers.

- epochs, lr, dropout, batch_size:

  Training hyper-parameters; `epochs` is the upper limit with early
  stopping.

- weight_decay, holdout, patience, tolerance:

  See
  [`ae_fit()`](https://impala-consortium.github.io/qtldeep/reference/ae_fit.md).

- loss:

  Loss overrides, see
  [`build_loss_map()`](https://impala-consortium.github.io/qtldeep/reference/build_loss_map.md);
  `NULL` uses the defaults of the data types.

- huber_delta:

  Huber threshold on the standardized scale (standard deviations);
  default 1.

- reverse:

  Order in which the decoder reconstructs the visits: `TRUE` from last
  to first (composite task). Independent of `bidirectional`.

- aux_outcome:

  Optional numeric vector with one auxiliary outcome per participant;
  enables the dual-headed decoder variant.

- aux_weight:

  Weight of the auxiliary prediction loss.

- device:

  Torch device, e.g. `"cpu"` or `"cuda"`.

- bidirectional:

  How the encoder reads the visits: `TRUE` reads them forwards and
  backwards and computes the latent code from the final states of both
  directions. Independent of `reverse`.

- masking:

  Masking mode: `"none"`, `"attribute"` or `"value"`, see
  [`random_mask()`](https://impala-consortium.github.io/qtldeep/reference/random_mask.md)
  and
  [`prediction_masks()`](https://impala-consortium.github.io/qtldeep/reference/prediction_masks.md).

- mask_rate:

  Share of masked units in training.

- seed:

  Optional random seed.

- verbose:

  Print training progress.

## Value

An object of class `qtldeep_lstm_ae` containing the trained network and
training configuration; `training` as in
[`ae_fit()`](https://impala-consortium.github.io/qtldeep/reference/ae_fit.md).
