# Fit a feed-forward autoencoder (Section 2.2.1)

Trains an encoder-decoder network to compress each visit into a latent
code and reconstruct its attribute values. The input of a visit is its
values, which of them were observed and the days since the participant's
first visit. The loss is computed on observed values only, see
[`masked_loss()`](https://impala-consortium.github.io/qtldeep/reference/masked_loss.md).

## Usage

``` r
ae_fit(
  prepared,
  attributes = NULL,
  latent_dim = 8L,
  hidden = c(64L, 32L),
  epochs = 50L,
  lr = 0.001,
  dropout = 0.2,
  batch_size = 32L,
  loss = NULL,
  huber_delta = 1,
  device = "cpu",
  seed = NULL,
  verbose = TRUE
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

- epochs, lr, dropout, batch_size:

  Training hyper-parameters.

- loss:

  Loss overrides, see
  [`build_loss_map()`](https://impala-consortium.github.io/qtldeep/reference/build_loss_map.md);
  `NULL` uses the defaults of the data types.

- huber_delta:

  Huber threshold on the standardized scale (standard deviations);
  default 1.

- device:

  Torch device, e.g. `"cpu"` or `"cuda"`.

- seed:

  Optional random seed.

- verbose:

  Print training progress.

## Value

An object of class `qtldeep_ae` containing the trained network and
training configuration.
