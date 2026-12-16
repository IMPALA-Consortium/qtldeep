# Train one network per fold of sites, together

Every epoch trains the network of each fold on the participants of the
other folds and computes each participant's loss under the network of
its own fold. Training stops by
[`one_se_epoch()`](https://impala-consortium.github.io/qtldeep/reference/one_se_epoch.md),
and every network keeps its weights of the common best epoch.

## Usage

``` r
cross_fit(make_trainer, site_id, site_fold, epochs, patience, verbose)
```

## Arguments

- make_trainer:

  Function without arguments returning a new trainer, see
  [`ae_trainer()`](https://impala-consortium.github.io/qtldeep/reference/ae_trainer.md).

- site_id:

  Site of every participant.

- site_fold:

  Fold of every site, see
  [`assign_site_folds()`](https://impala-consortium.github.io/qtldeep/reference/assign_site_folds.md).

- epochs:

  Upper limit of epochs.

- patience:

  Epochs without improvement before stopping.

- verbose:

  Print training progress.

## Value

An object of class `qtldeep_cross_fit` with the fitted `models` of all
folds, `site_fold` and `training`: the training loss per fold and epoch,
the mean out-of-fold loss and its standard error per epoch, and the best
and last epoch.
