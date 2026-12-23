# Mask the network input

Masked values are replaced by their fill value and marked as not
observed, like missing values.

## Usage

``` r
mask_input(input, mask, fill)
```

## Arguments

- input:

  Network input whose last dimension starts with `p` values and `p`
  observed indicators.

- mask:

  Column mask of the values, see
  [`column_mask()`](https://impala-consortium.github.io/qtldeep/reference/column_mask.md).

- fill:

  Fill value of every column, a tensor of length `p`.

## Value

`input` with the masked values filled and unobserved.
