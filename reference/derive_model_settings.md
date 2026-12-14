# Model settings derived from data size

Fills `batch_size`, `epochs` and `validation` left `NULL` from the data
size. With `n` training units, the batch size is `n / 30` rounded,
within 8 to 128 for
[`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
and 32 to 512 for
[`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md);
the number of epochs gives about 3,000 updates, within 20 to 300. The
validation share holds out 10% of the participants, at least 20 and at
most 200, and none below 40 participants.

## Usage

``` r
derive_model_settings(model, n_units, n_participants = n_units)
```

## Arguments

- model:

  Model settings from
  [`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md)
  or
  [`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md).

- n_units:

  Number of training units: participants for
  [`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md),
  visits for
  [`feedforward()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md).

- n_participants:

  Number of participants.

## Value

`model` with all settings set; the names of derived settings, if any,
are in its attribute `derived`.
