# Reconstruction loss per attribute

Reconstruction loss per attribute

## Usage

``` r
build_loss_map(loss, attributes, huber_delta)
```

## Arguments

- loss:

  `"huber"` (default) or `"mse"` for all attributes, or a named vector
  overriding the default for the named attributes.

- attributes:

  Attribute names.

- huber_delta:

  Huber threshold on the standardized scale.

## Value

Named character vector with the loss of every attribute.
