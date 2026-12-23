# Masks of the encoded columns

Masks of the encoded columns

## Usage

``` r
column_mask(masked, column_attribute, device)
```

## Arguments

- masked:

  Logical matrix or array by attribute, see
  [`random_mask()`](https://impala-consortium.github.io/qtldeep/reference/random_mask.md).

- column_attribute:

  Position of the attribute of every column.

- device:

  Torch device.

## Value

A float tensor with one entry per column, 1 where masked.
