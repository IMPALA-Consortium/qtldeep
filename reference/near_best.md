# Epochs close to the lowest loss

Epochs close to the lowest loss

## Usage

``` r
near_best(validation_loss, tolerance)
```

## Arguments

- validation_loss:

  Loss on the held-out participants per epoch.

- tolerance:

  Relative tolerance.

## Value

A logical vector, `TRUE` for epochs whose loss is within `tolerance` of
the lowest loss, relative to its absolute value.
