# Check training settings

Check training settings

## Usage

``` r
check_training_settings(
  epochs,
  batch_size,
  weight_decay = 0,
  validation = NULL,
  patience = 1L,
  refit = TRUE,
  tolerance = 0
)
```

## Arguments

- epochs, batch_size, weight_decay, validation, patience, refit,
  tolerance:

  See
  [`lstm()`](https://impala-consortium.github.io/qtldeep/reference/autoencoder.md).

## Value

`NULL`, invisibly; errors otherwise.
