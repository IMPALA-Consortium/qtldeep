# Best epoch: the earliest close to the lowest loss

Best epoch: the earliest close to the lowest loss

## Usage

``` r
best_epoch(validation_loss, tolerance = 0)
```

## Arguments

- validation_loss:

  Loss on the held-out participants per epoch.

- tolerance:

  Relative tolerance.

## Value

The earliest epoch whose loss is within `tolerance` of the lowest.
