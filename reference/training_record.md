# Record of a training run

Record of a training run

## Usage

``` r
training_record(loss, validation_loss, tolerance = 0)
```

## Arguments

- loss:

  Training loss per epoch.

- validation_loss:

  Loss on the held-out participants per epoch, empty without early
  stopping.

- tolerance:

  Relative tolerance, see
  [`best_epoch()`](https://impala-consortium.github.io/qtldeep/reference/best_epoch.md).

## Value

A list with `loss`, `validation_loss` (`NULL` without early stopping),
`best_epoch` (the last epoch without early stopping), `last_epoch`,
`holdout` (held-out participants, set by
[`autoencoder()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md))
and `refit`.
