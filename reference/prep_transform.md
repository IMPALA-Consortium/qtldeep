# Transform and standardize encoded attribute values

Transform and standardize encoded attribute values

## Usage

``` r
prep_transform(prep, x)
```

## Arguments

- prep:

  A `qtldeep_prep` object.

- x:

  Matrix of encoded attribute values, see
  [`encode_attributes()`](https://impala-consortium.github.io/qtldeep/reference/encode_attributes.md).

## Value

The standardized matrix; missing values stay missing.
