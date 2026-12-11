# Reconstruction loss per attribute

Reconstruction loss per attribute

## Usage

``` r
build_loss_map(loss, attributes, huber_delta, types = NULL)
```

## Arguments

- loss:

  `NULL` for the defaults of the data types, one loss for all numeric
  and ordinal attributes, or a vector named by attribute, see
  [`resolve_loss()`](https://impala-consortium.github.io/qtldeep/reference/resolve_loss.md).

- attributes:

  Attribute names.

- huber_delta:

  Huber threshold on the standardized scale.

- types:

  Optional data types named by attribute; all attributes are continuous
  if `NULL`.

## Value

Named character vector with the loss of every attribute.
