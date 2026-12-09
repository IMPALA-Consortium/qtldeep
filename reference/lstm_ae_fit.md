# Fit an LSTM autoencoder for sequential visit data (Section 2.2.2)

Trains a sequence-to-sequence LSTM autoencoder on per-participant visit
sequences. The input of a visit is its values, which of them were
observed and its two time inputs; the encoder compresses a participant's
visits into a latent vector (the transformed final hidden state), and
the decoder unrolls from this code to reconstruct the values, optionally
in reverse order. The mean-squared error is computed on observed values
only, see
[`masked_mse()`](https://impala-consortium.github.io/qtldeep/reference/masked_mse.md)
and ADR-0012. An optional auxiliary head can simultaneously predict an
outcome (e.g. a QTL metric) from the latent code.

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
  reverse = TRUE,
  aux_outcome = NULL,
  aux_weight = 0.5,
  device = "cpu",
  seed = NULL,
  verbose = TRUE
)
```

## Arguments

- prepared:

  Prepared data from
  [`prep_apply()`](https://impala-consortium.github.io/qtldeep/reference/prep_apply.md);
  uses `x`, `mask` and `time`.

- attributes:

  Attribute names; `x1`, `x2`, ... if `NULL`.

- latent_dim:

  Size of the latent code `z`.

- hidden_dim:

  Width of the LSTM hidden state.

- n_layers:

  Number of stacked LSTM layers.

- epochs, lr, dropout, batch_size:

  Training hyper-parameters.

- reverse:

  Reconstruct the sequence in reverse order (composite task).

- aux_outcome:

  Optional numeric vector with one auxiliary outcome per participant;
  enables the dual-headed decoder variant.

- aux_weight:

  Weight of the auxiliary prediction loss.

- device:

  Torch device, e.g. `"cpu"` or `"cuda"`.

- seed:

  Optional random seed.

- verbose:

  Print training progress.

## Value

An object of class `qtldeep_lstm_ae` containing the trained network and
training configuration.
