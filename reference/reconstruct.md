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

Model outputs in the standardized space, logits for binary and nominal
attributes: a matrix with one row per visit and one column per encoded
column for `qtldeep_ae`, a list of per-participant matrices for
`qtldeep_lstm_ae`.
