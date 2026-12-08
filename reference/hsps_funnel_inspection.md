# Print and plot a funnel inspection

Print and plot a funnel inspection

## Usage

``` r
# S3 method for class 'hsps_funnel_inspection'
print(x, top_patients = 5L, top_visits = 5L, top_attributes = 10L, ...)

# S3 method for class 'hsps_funnel_inspection'
plot(x, top_attributes = 10L, ...)
```

## Arguments

- x:

  An `hsps_funnel_inspection` object from
  [`inspect()`](https://impala-consortium.github.io/qtldeep/reference/inspect.md).

- top_patients, top_visits, top_attributes:

  Number of rows to show.

- ...:

  Unused.

## Value

[`print()`](https://rdrr.io/r/base/print.html) returns `x` invisibly;
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) returns a
`ggplot` of the attribute shares, coloured by attribute flag.
