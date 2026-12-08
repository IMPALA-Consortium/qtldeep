# Resolve the `loss` argument to one loss per attribute

A single unnamed value applies everywhere; a named vector overrides the
`"mse"` default for the listed attributes only.

## Usage

``` r
build_loss_map(loss, attributes)
```

## Arguments

- loss:

  Loss type(s), see
  [`ae_fit()`](https://impala-consortium.github.io/qtldeep/reference/ae_fit.md).

- attributes:

  Attribute names.

## Value

Named character vector of loss types.
