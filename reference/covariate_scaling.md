# Center, scale and fill of the encoded covariates

Numeric and ordinal covariates are standardized; binary covariates keep
0 and 1 and are filled with their training share, nominal indicators
with 0.

## Usage

``` r
covariate_scaling(data, kinds)
```

## Arguments

- data:

  Training data, one row per participant.

- kinds:

  Data types and levels of the covariates, see
  [`attribute_kinds()`](https://impala-consortium.github.io/qtldeep/reference/attribute_kinds.md).

## Value

A list with `covariate_center`, `covariate_scale` and `covariate_fill`,
one value per encoded column.
