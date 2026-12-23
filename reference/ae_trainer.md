# Trainer of a feed-forward autoencoder

Builds the network and returns functions that train and evaluate it on
given participants, so one or several networks can be trained by the
same loop, see
[`train_with_early_stopping()`](https://impala-consortium.github.io/qtldeep/reference/train_with_early_stopping.md)
and
[`cross_fit()`](https://impala-consortium.github.io/qtldeep/reference/cross_fit.md).

## Usage

``` r
ae_trainer(
  prepared,
  attributes,
  latent_dim,
  hidden,
  lr,
  dropout,
  batch_size,
  weight_decay,
  loss,
  huber_delta,
  device,
  masking = "none",
  mask_rate = 0.2
)
```

## Arguments

- prepared:

  Prepared data from
  [`prep_apply()`](https://impala-consortium.github.io/qtldeep/reference/prep_apply.md);
  uses `rows`, `rows_mask`, `rows_time`, `types` and `columns`.

- attributes:

  Attribute names; those of `prepared` if `NULL`.

- latent_dim:

  Size of the latent code `z`.

- hidden:

  Integer vector of hidden layer widths for the encoder; the decoder
  mirrors it.

- weight_decay:

  Strength of the decoupled weight decay.

- loss:

  Loss overrides, see
  [`build_loss_map()`](https://impala-consortium.github.io/qtldeep/reference/build_loss_map.md);
  `NULL` uses the defaults of the data types.

- huber_delta:

  Huber threshold on the standardized scale (standard deviations);
  default 1.

- device:

  Torch device, e.g. `"cpu"` or `"cuda"`.

- masking:

  Masking mode: `"none"` or `"attribute"`, see
  [`random_mask()`](https://impala-consortium.github.io/qtldeep/reference/random_mask.md)
  and
  [`prediction_masks()`](https://impala-consortium.github.io/qtldeep/reference/prediction_masks.md).

- mask_rate:

  Share of masked units in training.

## Value

A list with `n_units` (participants), `net`, `train_epoch(units)` (mean
batch loss), `loss(units)` (pooled loss), `participant_loss(units)` (one
loss per participant, in the order of `sort(units)`) and
`finish(training)` (the fitted `qtldeep_ae`).
