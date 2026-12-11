# Direction-aware control limits per attribute

Direction-aware control limits per attribute

## Usage

``` r
attribute_limits(x, df, params)
```

## Arguments

- x:

  An `hsps` object.

- df:

  Attribute scores with `panel`, `direction` and `exposure`.

- params:

  Funnel parameters per panel.

## Value

Output of
[`funnel_limits()`](https://impala-consortium.github.io/qtldeep/reference/funnel_limits.md)
with a `panel` column.
