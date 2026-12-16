# Train one network with early stopping

Train one network with early stopping

## Usage

``` r
train_with_early_stopping(
  trainer,
  holdout,
  epochs,
  patience,
  tolerance,
  verbose
)
```

## Arguments

- trainer:

  A trainer from
  [`ae_trainer()`](https://impala-consortium.github.io/qtldeep/reference/ae_trainer.md)
  or
  [`lstm_ae_trainer()`](https://impala-consortium.github.io/qtldeep/reference/lstm_ae_trainer.md).

- holdout:

  Optional logical vector, one value per participant, `TRUE` for
  held-out participants.

- epochs:

  Upper limit of epochs.

- patience, tolerance:

  See
  [`early_stop_epoch()`](https://impala-consortium.github.io/qtldeep/reference/early_stop_epoch.md).

- verbose:

  Print training progress.

## Value

The record of the training, see
[`training_record()`](https://impala-consortium.github.io/qtldeep/reference/training_record.md);
the network of `trainer` holds the weights of the best epoch.
