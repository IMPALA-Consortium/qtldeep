# Reconstruct observations with a trained autoencoder

Reconstruct observations with a trained autoencoder

## Usage

``` r
reconstruct(object, newdata, ...)
```

## Arguments

- object:

  A trained model (`qtldeep_ae` or `qtldeep_lstm_ae`).

- newdata:

  For `qtldeep_ae`, a numeric matrix of visits; for `qtldeep_lstm_ae`, a
  `qtldeep_seqs` object or list of per-subject matrices.

- ...:

  Unused.

## Value

Reconstructions in the input (e.g. normalized) space: a matrix for
`qtldeep_ae`, a list of per-subject matrices for `qtldeep_lstm_ae`.
