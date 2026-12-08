# Fit an LSTM autoencoder for sequential visit data (Section 2.2.2)

Trains a sequence-to-sequence LSTM autoencoder on per-subject visit
sequences. The encoder compresses a patient's chronological visit
vectors into a latent vector (the transformed final hidden state); the
decoder unrolls from this code to reconstruct the visit sequence,
optionally in reverse order, capturing cross-variable correlations and
temporal patterns such as trends and abrupt shifts. An optional
auxiliary head can simultaneously predict an outcome (e.g. a QTL metric)
from the latent code.

## Usage

``` r
lstm_ae_fit(
  seqs,
  latent_dim = 16L,
  hidden_dim = 32L,
  n_layers = 1L,
  epochs = 50L,
  lr = 0.001,
  dropout = 0.2,
  batch_size = 16L,
  loss = "mse",
  reverse = TRUE,
  aux_outcome = NULL,
  aux_weight = 0.5,
  nb_theta = 10,
  device = "cpu",
  seed = NULL,
  verbose = TRUE
)
```

## Arguments

- seqs:

  A `qtldeep_seqs` object from
  [`prep_sequences()`](https://impala-consortium.github.io/qtldeep/reference/prep_sequences.md),
  or a list of per-subject numeric matrices (visits x attributes).

- latent_dim:

  Size of the latent code `z`.

- hidden_dim:

  Width of the LSTM hidden state.

- n_layers:

  Number of stacked LSTM layers.

- epochs, lr, dropout, batch_size:

  Training hyper-parameters.

- loss:

  Either a single loss type applied to all attributes, or a named
  character vector mapping attribute names to `"mse"`, `"bce"`,
  `"poisson"` or `"negbin"`.

- reverse:

  Reconstruct the sequence in reverse order (composite task).

- aux_outcome:

  Optional numeric vector with one auxiliary outcome per subject;
  enables the dual-headed decoder variant.

- aux_weight:

  Weight of the auxiliary prediction loss.

- nb_theta:

  Dispersion (size) parameter of the negative-binomial loss.

- device:

  Torch device, e.g. `"cpu"` or `"cuda"`.

- seed:

  Optional random seed.

- verbose:

  Print training progress.

## Value

An object of class `qtldeep_lstm_ae` containing the trained network and
training configuration.
