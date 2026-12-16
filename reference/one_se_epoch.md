# Best epoch once cross-fitting should stop

An epoch improves on the last improvement only if it lowers the mean
loss by more than one standard error of the last improvement.

## Usage

``` r
one_se_epoch(mean_loss, se, patience)
```

## Arguments

- mean_loss:

  Mean out-of-fold loss per epoch.

- se:

  Its standard error per epoch.

- patience:

  Epochs without improvement before stopping.

## Value

[`one_se_best()`](https://impala-consortium.github.io/qtldeep/reference/one_se_best.md)
if the last `patience` epochs did not improve, otherwise `NULL`.
