# Network input of the LSTM autoencoder

Network input of the LSTM autoencoder

## Usage

``` r
lstm_input(prepared, device)
```

## Arguments

- prepared:

  Prepared data from
  [`prep_apply()`](https://impala-consortium.github.io/qtldeep/reference/prep_apply.md).

- device:

  Torch device.

## Value

An (N, T, 2 columns + 2) tensor: values, observed indicators and the two
time inputs.
