# Network input of the feed-forward autoencoder

Network input of the feed-forward autoencoder

## Usage

``` r
ae_input(prepared, device)
```

## Arguments

- prepared:

  Prepared data from
  [`prep_apply()`](https://impala-consortium.github.io/qtldeep/reference/prep_apply.md).

- device:

  Torch device.

## Value

A (visits, 2 columns + 1 + covariate columns) tensor: values, observed
indicators, days since the first visit and the encoded covariates, which
only the decoder receives.
