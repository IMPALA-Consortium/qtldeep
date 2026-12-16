# Best epoch by the one-standard-error rule

Best epoch by the one-standard-error rule

## Usage

``` r
one_se_best(mean_loss, se)
```

## Arguments

- mean_loss:

  Mean out-of-fold loss per epoch.

- se:

  Its standard error per epoch.

## Value

The earliest epoch whose mean loss is within one standard error, taken
at the lowest mean, of the lowest mean.
