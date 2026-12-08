# Direction mask for residuals (Eq. 2)

Keeps only residuals aligned with the declared risk direction and sets
the opposite sign to zero.

## Usage

``` r
direction_mask(r, directions)
```

## Arguments

- r:

  Residual matrix, one column per attribute.

- directions:

  Risk direction per column.

## Value

The masked residual matrix.
