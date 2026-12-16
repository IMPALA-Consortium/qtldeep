# Trainer of an LSTM autoencoder

Trainer of an LSTM autoencoder

## Usage

``` r
lstm_ae_trainer(
  prepared,
  attributes,
  latent_dim,
  hidden_dim,
  n_layers,
  lr,
  dropout,
  batch_size,
  weight_decay,
  loss,
  huber_delta,
  reverse,
  aux_outcome,
  aux_weight,
  device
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

- loss:

  Loss overrides, see
  [`build_loss_map()`](https://impala-consortium.github.io/qtldeep/reference/build_loss_map.md);
  `NULL` uses the defaults of the data types.

- huber_delta:

  Huber threshold on the standardized scale (standard deviations);
  default 1.

- reverse:

  Reconstruct the sequence in reverse order (composite task).

- aux_outcome:

  Optional numeric vector with one auxiliary outcome per participant;
  enables the dual-headed decoder variant.

- aux_weight:

  Weight of the auxiliary prediction loss.

- device:

  Torch device, e.g. `"cpu"` or `"cuda"`.

## Value

A list as from
[`ae_trainer()`](https://impala-consortium.github.io/qtldeep/reference/ae_trainer.md);
[`participant_loss()`](https://impala-consortium.github.io/qtldeep/reference/participant_loss.md)
covers the reconstruction only, `loss()` also the auxiliary outcome.
