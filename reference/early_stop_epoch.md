# Best epoch once training should stop

An epoch improves on the last improvement only if it lowers the loss by
more than `tolerance`, relative to the loss of the last improvement.

## Usage

``` r
early_stop_epoch(validation_loss, patience, tolerance = 0)
```

## Arguments

- validation_loss:

  Loss on the held-out participants per epoch so far.

- patience:

  Epochs without improvement before stopping.

- tolerance:

  Relative tolerance, see
  [`near_best()`](https://impala-consortium.github.io/qtldeep/reference/near_best.md).

## Value

[`best_epoch()`](https://impala-consortium.github.io/qtldeep/reference/best_epoch.md)
if the last `patience` epochs did not improve, otherwise `NULL`.
