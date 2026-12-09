# Return standardized values to the data scale

Reverses the standardization and, for skewed attributes, the log
transform: `exp(z * scale + center) - offset`.

## Usage

``` r
prep_inverse(prep, z)
```

## Arguments

- prep:

  A `qtldeep_prep` object.

- z:

  Matrix of standardized values, one column per attribute.

## Value

A matrix on the data scale.
