# Transform encoded attribute values

Transform encoded attribute values

## Usage

``` r
transform_values(prep, x)
```

## Arguments

- prep:

  A `qtldeep_prep` object or a list with `attributes`, `transform` and
  `offset`.

- x:

  Matrix of encoded attribute values, see
  [`encode_attributes()`](https://impala-consortium.github.io/qtldeep/reference/encode_attributes.md).

## Value

`x` with `"log"` attributes as `log(x + offset)` and `"sqrt"` attributes
as `sqrt(x)`.
