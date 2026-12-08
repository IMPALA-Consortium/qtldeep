# Direction-aware control limits per attribute

Direction-aware control limits per attribute

## Usage

``` r
attribute_limits(x, df, params, attributes)
```

## Arguments

- x:

  An `hsps` object.

- df:

  Attribute scores with `attribute` and `exposure`.

- params:

  Funnel parameters per attribute.

- attributes:

  Attributes to include.

## Value

Output of
[`funnel_limits()`](https://impala-consortium.github.io/qtldeep/reference/funnel_limits.md)
with an `attribute` column.
