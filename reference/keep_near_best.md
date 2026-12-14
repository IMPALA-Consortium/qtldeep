# Keep the weights of epochs close to the lowest loss

The best epoch is only known once training stops, so the weights of all
epochs that may still become the best are kept.

## Usage

``` r
keep_near_best(candidates, net, validation_loss, tolerance)
```

## Arguments

- candidates:

  Named list of kept weights, by epoch.

- net:

  The network after the last epoch.

- validation_loss:

  Loss on the held-out participants per epoch.

- tolerance:

  Relative tolerance.

## Value

`candidates` with the weights of the last epoch if it is close to the
lowest loss, without epochs that no longer are.
