# Create a data reference from a function argument

Create a data reference from a function argument

## Usage

``` r
data_ref(data, expr, columns)
```

## Arguments

- data:

  The data frame passed to the calling function.

- expr:

  The unevaluated argument, from
  [`substitute()`](https://rdrr.io/r/base/substitute.html).

- columns:

  Columns covered by the fingerprint.

## Value

An `hsps_dataref` object.
