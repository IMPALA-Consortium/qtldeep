# Reconstruct observations with a trained autoencoder

Reconstruct observations with a trained autoencoder

## Usage

``` r
reconstruct(object, prepared, ...)
```

## Arguments

- object:

  A trained model (`qtldeep_ae` or `qtldeep_lstm_ae`).

- prepared:

  Prepared data from
  [`prep_apply()`](https://impala-consortium.github.io/qtldeep/reference/prep_apply.md).

- ...:

  Unused.

## Value

Reconstructions in the standardized space: a matrix with one row per
visit for `qtldeep_ae`, a list of per-participant matrices for
`qtldeep_lstm_ae`.
