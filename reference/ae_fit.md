# Fit a feed-forward autoencoder (Section 2.2.1)

Trains an encoder-decoder network to compress each visit's attribute
vector into a latent code and reconstruct it, minimizing a
reconstruction loss. The loss can be chosen per attribute: mean-squared
error for continuous variables, binary cross-entropy for binary
outcomes, or Poisson / negative-binomial negative log-likelihood for
counts.

## Usage

``` r
ae_fit(
  x,
  latent_dim = 8L,
  hidden = c(64L, 32L),
  epochs = 50L,
  lr = 0.001,
  dropout = 0.2,
  batch_size = 32L,
  loss = "mse",
  nb_theta = 10,
  device = "cpu",
  seed = NULL,
  verbose = TRUE
)
```

## Arguments

- x:

  Numeric matrix with one row per visit (use normalized values, e.g.
  from
  [`prep_sequences()`](https://impala-consortium.github.io/qtldeep/reference/prep_sequences.md)).

- latent_dim:

  Size of the latent code `z`.

- hidden:

  Integer vector of hidden layer widths for the encoder; the decoder
  mirrors it.

- epochs, lr, dropout, batch_size:

  Training hyper-parameters.

- loss:

  Either a single loss type applied to all attributes, or a named
  character vector mapping attribute names to one of `"mse"`, `"bce"`,
  `"poisson"`, `"negbin"`.

- nb_theta:

  Dispersion (size) parameter of the negative-binomial loss.

- device:

  Torch device, e.g. `"cpu"` or `"cuda"`.

- seed:

  Optional random seed.

- verbose:

  Print training progress.

## Value

An object of class `qtldeep_ae` containing the trained network and
training configuration.
